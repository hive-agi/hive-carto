;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.scan-run
  "Scan execution + async dispatch: per-scope lifecycle run, serial
   multi-scope loop with heap admission, workspace fan-out, and the
   fire-and-forget scan handler.

   Every redef-able collaborator (lifecycle seams, expansion, verify)
   arrives via a `deps` map built by the owning handler ns from its own
   vars at call time, so with-redefs interception at the old names keeps
   working."
  (:require [clojure.string :as str]
            [hive-carto.cartography.config :as carto-config]
            [hive-carto.cartography.handlers.common :refer [text-result coerce-string-vec]]
            [hive-carto.cartography.handlers.scan-state :as sstate]
            [hive-carto.cartography.scan :as scan]
            [hive-cache.mem-guard :as mem-guard]
            [hive-spi.log.ports :as log]
            [hive-cache.events :as cev]
            [hive-dsl.result :as r]
            [hive-carto.cartography.scan.delta :as delta]
            [hive-carto.cartography.baseline :as baseline]))

(defn resolve-scope-list
  "Pick the list of project-ids to scan from the incoming params.
   Order of precedence:
     1. :scopes (seq) — multi-scope batch (de-duped, blanks dropped)
     2. :scope  (str) — legacy single-scope
     3. default      — [\"hive-mcp\"]"
  [{:keys [scope scopes]}]
  (let [multi (coerce-string-vec scopes)]
    (cond
      (seq multi) (into [] (distinct) multi)
      scope       [scope]
      :else       [carto-config/default-project-id])))

(defn await-heap-headroom!
  "Heap-pressure admission gate, run BEFORE each scope. On :ok returns at once.
   On :soft/:hard: surface a `:throttled` status and poll (250ms) until heap
   clears (:ok) or `wait-max-ms` elapses, leaving collection to the JVM's own
   collector (never an explicit GC, which would pause every agent in the shared
   JVM). On timeout it PROCEEDS best-effort (logs loudly) — never hangs the
   fan-out forever, never silently drops a scope (user-chosen 'block until
   recovered' policy). Returns {:best-effort? bool :heap-pct int}."
  [project-id wm wait-max-ms]
  (let [deadline (+ (System/currentTimeMillis) (long wait-max-ms))]
    (loop [prev nil]
      (let [{:keys [level snapshot heap-pct]} (mem-guard/check prev wm)]
        (cond
          (= :ok level)
          {:best-effort? false :heap-pct heap-pct}

          (>= (System/currentTimeMillis) deadline)
          (do (log/warn "carto run-scopes!: heap still pressured after" wait-max-ms
                        "ms (" heap-pct "% heap) — proceeding best-effort for" project-id)
              {:best-effort? true :heap-pct heap-pct})

          :else
          (do (scan/mark-throttled! project-id heap-pct wait-max-ms)
              (Thread/sleep 250)
              (recur snapshot)))))))

(defn probe-delta
  "Impure probe of one scope's pre-scan state, shaped for `delta/decide`.

   Heals a stale sidecar dump first (`scan/sync-source-paths!`) so a widened
   `:source-paths` surfaces as `:coverage-changed?` instead of hiding behind a
   hash set that never tracked the newly covered roots. The cold/warm-stale/
   warm-fresh call itself is delegated to `baseline` — the same classifier
   `carto auto` and `handle-sync` route on — so the three can never disagree.

   Trust is an ALLOWLIST on `:added-detection`: only `:ok` is a computed
   answer. Every other value means the state is unknown and must land on
   `:strategy nil` so `delta/decide` refuses to skip:
     - the collect threw (store down, scope unresolvable) → state nil, or
     - `:roots-unresolved` — source roots did not resolve, :added not walked, or
     - `:no-baseline` — no stored hashes, so neither :added nor :deleted is
       computable.
   Each reports `:changed-count 0`, byte-identical to a genuinely clean scope;
   trusting that once already caused the gate to skip a stale hive-knowledge."
  [project-id force?]
  (let [dir   (r/rescue nil (:project-dir (carto-config/resolve-scan-scope project-id)))
        sp    (when dir (r/rescue nil (scan/sync-source-paths! project-id dir)))
        state (r/rescue nil (baseline/collect-state {:scope project-id}))
        trust? (and (some? state)
                    (= :ok (:added-detection state)))
        desc  (when trust? (baseline/classify state))]
    {:force?            (boolean force?)
     :coverage-changed? (boolean (:changed? sp))
     :strategy          (:strategy desc)
     :stored-count      (or (:baseline desc) (:total-tracked state))}))

(defn delta-gate*
  "Probe + decide for one scope. Returns the `delta/decide` verdict enriched
   with `:stored-count` so the caller can shape a skipped result. deps:
   {:probe-fn (fn [project-id force?] -> probe)}."
  [{:keys [probe-fn]} project-id opts]
  (let [probe (probe-fn project-id (:force? opts))]
    (merge (delta/decide probe)
           (select-keys probe [:stored-count]))))

(defn scan-finished-events
  "Build distinct cache-invalidation and detector-sweep events from one
   completion payload. The registry holds only one handler per event id."
  [payload]
  [[:carto/scan-finished payload]
   [:carto/detector-sweep-requested payload]])

(defn emit-scan-finished!
  "Invalidate the scope's detector cache synchronously (bus-independent) and
   best-effort emit :carto/scan-finished on the app event bus for observers.
   The app-bus emit is swallowed if hive-events is not loaded — observability
   MUST NOT block the scan completion path.

   The payload carries :root — the scope's on-disk project root, or nil when
   it does not resolve to an existing directory. A distinct sweep request
   lets the scheduler observe completion without replacing the cache handler."
  [project-id state-map]
  (r/rescue nil (cev/invalidate-detector-scope! project-id))
  (when-let [d (sstate/resolvef 'hive.events/dispatch-sync)]
    (let [root (r/rescue nil
                         (let [p (carto-config/scope->project-dir project-id)]
                           (when (and (string? p)
                                      (.isDirectory (java.io.File. ^String p)))
                             p)))
          payload {:project-id project-id
                   :root       root
                   :status     (:status state-map)
                   :result     (:result state-map)
                   :error      (:error state-map)}]
      ;; Separate best-effort dispatches: an absent cache subscriber must not
      ;; prevent the scheduler from receiving its own event.
      (doseq [event (scan-finished-events payload)]
        (r/rescue nil (d event))))))

(defn seed-running!*
  "Stamp :running state for project-id and mirror to the :carto slot.
   Atom-first; KG persist runs synchronously against Datalevin (LMDB
   internally serializes writers, so concurrent fan-out is safe).
   deps: {:persist-and-stamp!}."
  [{:keys [persist-and-stamp!]} project-id]
  (let [started {:status     :running
                 :started-at (System/currentTimeMillis)}]
    (swap! sstate/scan-state assoc project-id started)
    (persist-and-stamp! project-id started)
    started))

(defn finalize-scope!*
  "Finalize a scope with either a scan-project! result or an error message.
   Mirrors state to the :carto slot + emits :carto/scan-finished.

   Atom-first ordering: the terminal state is swapped into `scan-state`
   BEFORE the KG persist runs. Datalevin's LMDB transactor serializes
   writers internally, so concurrent finalizes are safe — the synchronous
   persist remains observable to immediate `status` reads.

   The `:worktree` a scan recorded when it started (`record-worktree!*`) is
   carried into the terminal state, so the proof survives an error as well.
   deps: {:persist-and-stamp! :emit-scan-finished!}."
  [{:keys [persist-and-stamp! emit-scan-finished!]} project-id {:keys [result error]}]
  (let [prior      (get @sstate/scan-state project-id)
        ;; Prefer :started-at; fall back to :scheduled-at when a scope is
        ;; finalized without ever seeding :running (so persisted elapsed stays
        ;; meaningful). Never fabricate a timestamp — that hides a 0-duration
        ;; scan; when both are nil, warn so the totality gap is visible.
        started-at (or (:started-at prior) (:scheduled-at prior))
        _          (when (nil? started-at)
                     (log/warn "finalize-scope!: terminal state with nil started-at for" project-id))
        finished   (cond-> (merge (select-keys prior [:scan-id :project-dir :worktree])
                            {:started-at  started-at
                             :finished-at (System/currentTimeMillis)})
                     result (assoc :status (if (seq (:errors result)) :error :done)
                                   ;; Durably record a partial/incomplete scan so status +
                                   ;; freshness readers see the staleness (a partial index
                                   ;; reported clean is a false-negative). Status stays in its
                                   ;; known enum; the flag carries the dirtiness.
                                   :needs-rescan (boolean (:needs-rescan result))
                                   :result result)
                     error  (assoc :status :error
                                   :error  error))]
    ;; Atom-first: terminal state is visible immediately.
    (swap! sstate/scan-state assoc project-id finished)
    ;; Synchronous persist to :carto slot — LMDB serializes internally.
    (persist-and-stamp! project-id finished)
    (emit-scan-finished! project-id finished)
    finished))

(defn record-worktree!*
  "Record, on `project-id`'s scan-state row, the WorktreeScope its scan runs
   on, as `:worktree`, BEFORE the scan does any work, and mirror the row to
   the :carto slot. A worktree's delta scan thereby leaves the proof the
   dead-worktree retirement reads (`worktree.retired/scan-state-worktree`:
   recorded for this main dir) when it STARTS, so a scan that never finishes
   still leaves it. A scope that is not a linked worktree records nothing.
   Returns the recorded WorktreeScope, or nil.
   deps: {:resolve-scope (scope -> {:worktree ...}) :persist-and-stamp!}."
  [{:keys [resolve-scope persist-and-stamp!]} project-id]
  (when-let [w (:worktree (resolve-scope project-id))]
    (let [w     (select-keys w [:parent-id :scope-id :branch :main-dir :worktree-dir])
          state (get (swap! sstate/scan-state update project-id assoc :worktree w)
                     project-id)]
      (persist-and-stamp! project-id state)
      w)))

(defn- with-retire-report
  "`result` carrying the scan's dead-worktree `report` under `:universe`,
   when the report names anything (or failed). A result that already carries
   `:universe` (the incremental route ran a sync, which reports the same) is
   left as it is. Pure."
  [result report]
  (if (and (map? result)
           (not (contains? result :universe))
           (or (seq (:retire-candidates report))
               (seq (:retire-deferred report))
               (seq (:retire-renamed report))
               (:error report)))
    (assoc result :universe report)
    result))

(def default-phase-deadlines-ms
  "Per-phase deadlines for a CLAIMED scan, phase -> ms. Only `:starting` is
   bounded: it is the window between the worker's claim and the pipeline's
   first phase write, where no legitimate work takes minutes (the retire
   report, the delta probe, scope and source-path setup). The later phases
   scale with the repository and report their own progress."
  {:starting 120000})

(defn phase-deadlines-ms
  "`default-phase-deadlines-ms` with the `:starting` deadline overridable from
   HIVE_CARTO_SCAN_STARTING_DEADLINE_MS (a non-positive value switches it off)."
  []
  (let [env (some-> (System/getenv "HIVE_CARTO_SCAN_STARTING_DEADLINE_MS")
                    str/trim parse-long)]
    (cond-> default-phase-deadlines-ms
      env (assoc :starting env))))

(defn phase-overdue
  "Pure. `progress` (a scan.progress slot) at wall clock `now-ms` against
   `deadlines` (phase -> ms) -> {:phase :elapsed-ms :deadline-ms} when the slot
   has sat in a phase longer than that phase's positive deadline, else nil."
  [progress now-ms deadlines]
  (let [phase    (:phase progress)
        deadline (get deadlines phase)
        since    (:phase-started-at progress)]
    (when (and phase since deadline (pos? (long deadline)))
      (let [elapsed (max 0 (- (long now-ms) (long since)))]
        (when (> elapsed (long deadline))
          {:phase phase :elapsed-ms elapsed :deadline-ms (long deadline)})))))

(defn overdue-message
  "Pure. The failure text for a `phase-overdue` verdict: names the phase and
   how long the scan sat in it."
  [project-id {:keys [phase elapsed-ms deadline-ms]}]
  (str "scan of " project-id " wedged in phase " phase " for " elapsed-ms
       " ms (deadline " deadline-ms " ms): the worker claimed it but the pipeline"
       " never reported progress. The scan was abandoned; rerun it, and if it"
       " repeats check the scope's source-path sync and the index backend."))

(defn run-under-phase-deadline!
  "Run `thunk` on its own thread and return its value, polling every
   `poll-ms` the scan progress `progress-fn` reads for `project-id`. When
   `phase-overdue` says the slot has sat in a bounded phase too long, the
   thread is cancelled and this throws an ex-info (tag :carto/scan-phase-deadline)
   whose message names the phase and the elapsed time, so the caller finalizes
   the scan as an error with a reason instead of leaving it in that phase for
   ever. A throw inside `thunk` is rethrown as itself."
  [{:keys [progress-fn deadlines poll-ms now-ms]} project-id thunk]
  (let [fut (future (thunk))
        now (or now-ms #(System/currentTimeMillis))]
    (loop []
      (let [v (try (deref fut (long (or poll-ms 250)) ::pending)
                   (catch java.util.concurrent.ExecutionException e
                     (throw (or (.getCause e) e))))]
        (if-not (= ::pending v)
          v
          (if-let [overdue (phase-overdue (progress-fn project-id) (now) deadlines)]
            (do (future-cancel fut)
                (throw (ex-info (overdue-message project-id overdue)
                                (assoc overdue :tag :carto/scan-phase-deadline))))
            (recur)))))))

(defn- route-scan
  "Retire report, delta gate and the routed scan of one scope: {:result
   :retired}. The gate skips the pipeline, routes a warm-stale scope to the
   incremental scan, else runs the full scan-project!."
  [{:keys [delta-gate incremental! retire-report!]} project-id opts]
  (let [retired (when retire-report!
                  (r/rescue {:retire-candidates [] :retire-deferred []
                             :retire-renamed [] :error :retire-report-failed}
                    (retire-report! project-id)))
        gate    (when delta-gate (delta-gate project-id opts))
        result  (cond
                  (:skip? gate)
                  (delta/skipped-result project-id (:stored-count gate))

                  (and incremental! (= :warm-stale (:reason gate)))
                  (assoc (incremental! project-id) :routed :incremental)

                  :else
                  (scan/scan-project! {:scope project-id}))]
    {:result result :retired retired}))

(defn run-scope!*
  "Execute the scan pipeline for a single project-id under the shared
   lifecycle. Seeds :running if not already (idempotent); finalizes with
   :done/:error. Returns the finished state map. deps: {:scan-running?
   :seed-running! :finalize-scope! :delta-gate :incremental!
   :record-worktree! :retire-report!}.

   `:record-worktree!` is optional — (fn [project-id] -> any). It runs right
   after the seed, BEFORE any scanning, so a worktree's delta scan records
   which main checkout it belongs to when it STARTS: a scan that never
   finishes still leaves the proof the dead-worktree retirement reads.

   `:retire-report!` is optional — (fn [project-id] -> report). The same
   dead-worktree retirement a sync runs before it routes
   (`handlers.sync/retire-report!`), run here before the gate so a direct or
   forced scan reports a main checkout's removed worktree scopes too. It
   only reports; its report rides the result under `:universe`. A report
   that throws never fails the scan.

   `:delta-gate` is optional — (fn [project-id opts] -> {:skip? :reason
   :stored-count}). When it answers `:skip? true` the entire pipeline (LSP
   dump, parse, embed, edge rebuild) is bypassed and the scope finalizes with
   a synthetic skipped result. An absent gate always scans, i.e. the
   pre-gate behaviour.

   `:incremental!` is optional — (fn [project-id] -> result-map). A
   `{:skip? false :reason :warm-stale}` verdict routes here instead of the
   full pipeline: only hash-stale files are re-scanned. The result is tagged
   `:routed :incremental`; pass force=true for a full rebuild. Absent fn or
   any other reason -> full scan-project!, the pre-routing behaviour."
  ([deps project-id] (run-scope!* deps project-id nil))
  ([{:keys [scan-running? seed-running! finalize-scope! delta-gate incremental!
            record-worktree! retire-report!]} project-id opts]
   (when-not (scan-running? project-id)
     (seed-running! project-id))
   ;; The scan is claimed: the dispatch-time :queued progress slot is no
   ;; longer true. Every route (skip, incremental, full) passes here, so a
   ;; claimed scan can never render `queued: position 1/1` again.
   (scan/mark-started! project-id)
   (when record-worktree!
     (r/rescue nil (record-worktree! project-id)))
   (try
     (run-under-phase-deadline!
      {:progress-fn scan/progress :deadlines (phase-deadlines-ms)}
      project-id
      (fn []
        (let [{:keys [result retired]}
              (route-scan {:delta-gate delta-gate :incremental! incremental!
                           :retire-report! retire-report!}
                          project-id opts)]
          (finalize-scope! project-id {:result (with-retire-report result retired)}))))
     (catch Exception e
       (log/error "Async scan failed for" project-id ":" (ex-message e))

       (finalize-scope! project-id {:error (ex-message e)})))))

(defn run-scopes!*
  "Run `(:run-scope! deps)` once per project-id, serially, with heap-pressure
   admission control: before each scope block (bounded) until heap clears via
   `await-heap-headroom!`. Errors inside run-scope! are swallowed into state,
   so a mid-batch failure does not short-circuit the loop.

   `opts` (e.g. {:force? true}) is forwarded to each run-scope! call so the
   delta gate can be bypassed per dispatch. When the dispatch has already
   admitted the scope before claiming it, :heap-admitted? avoids a second
   admission wait after the claim; it is removed before forwarding opts."
  ([deps project-ids] (run-scopes!* deps project-ids nil))
  ([{:keys [run-scope!]} project-ids opts]
   (let [wm       (carto-config/heap-watermarks)
         wait-max (carto-config/heap-wait-max-ms)]
     (doseq [pid project-ids]
       (when-not (:heap-admitted? opts)
         (await-heap-headroom! pid wm wait-max))
       (run-scope! pid (dissoc opts :heap-admitted?))))))

(defn heartbeat-interval-ms
  "How often a dispatch refreshes a queued job's `:worker-seen-at`: ten beats
   inside one claim timeout, floored at a second.

   DERIVED from the timeout rather than configured beside it, so the two
   cannot drift into a window where a live worker still reads as dead."
  [timeout-ms]
  (max 1000 (quot (or timeout-ms sstate/default-queue-timeout-ms) 10)))

(defn start-queue-heartbeat!
  "Refresh `:worker-seen-at` every `interval-ms` for each job in `jobs` that
   still owns its queue slot, for as long as `owner` is alive. Returns a
   zero-arg stop fn.

   The beat belongs to the DISPATCH, not to the scope currently running. While
   jobs 2..n wait behind job 1 nothing else refreshes them, so under a
   recency-based `queue-stale?` they would time out behind a long scope — the
   guarantee `scan_liveness_test` pins.

   It is tied to `owner`'s liveness and not only to a `finally`, because a
   killed thread never runs one: a beat that outlived its dispatch would make
   a dead worker look alive forever, which is the failure this exists to end.

   `touch!` is `(fn [project-id scan-id now-ms])` — an IN-MEMORY refresh. It
   already no-ops for any job that has left :queued/:scheduled, so a claimed,
   finished or cancelled job stops being beaten without the beat tracking
   status itself."
  [touch! jobs interval-ms ^Thread owner]
  (let [running (atom true)
        alive?  (fn [] (and @running (.isAlive owner)))
        beat    (Thread.
                 ^Runnable
                 (fn []
                   (try
                     (while (alive?)
                       (Thread/sleep (long interval-ms))
                       (when (alive?)
                         (let [now (System/currentTimeMillis)]
                           (doseq [{:keys [project-id scan-id]} jobs]
                             (when scan-id
                               (touch! project-id scan-id now))))))
                     (catch InterruptedException _ nil)
                     (catch Exception e
                       (log/debug "carto scan heartbeat stopped:"
                                  (ex-message e)))))
                 "carto-scan-heartbeat")]
    (.setDaemon beat true)
    (.start beat)
    (fn stop-heartbeat! []
      (reset! running false)
      (.interrupt beat))))

(defn run-scan-async!*
  "Internals of the async scan future: workspace expansion, backend verify,
   durable per-descendant queue marking, then claim + scan. `raw-list` is
   the pre-expansion scope list (already de-duped + filtered for in-flight);
   each scope already carries a persisted queue identity.

   While the queue is worked through, a HEARTBEAT refreshes `:worker-seen-at`
   for every job still queued (see `start-queue-heartbeat!`). That is what
   lets `scan-state/queue-stale?` time out on SILENCE instead of on the mere
   absence of the field: a live dispatch keeps its whole queue alive however
   long the head scope takes, and a dispatch that died stops beating, so its
   queue becomes recoverable within one timeout instead of wedging forever.

   Errors are caught + logged + stamped onto every raw scope as `:error` (so
   a failed dispatch is observable via `status` rather than hanging in
   `:queued` forever). deps: {:expand-scope-list :scan-in-flight?
   :queue-active? :mark-scheduled! :mark-queue-position! :claim-queued!
   :fail-queued! :mark-fanned-out! :verify-carto-backend! :seed-running!
   :run-scopes!}. Optional :await-headroom! admits a scope before its claim;
   the production boundary supplies the heap-pressure gate.

   `opts` (e.g. {:force? true}) is forwarded to the scan loop."
  ([deps raw-list] (run-scan-async!* deps raw-list nil))
  ([{:keys [expand-scope-list scan-in-flight? queue-active? mark-scheduled!
            mark-queue-position! claim-queued! fail-queued! mark-fanned-out!
            verify-carto-backend! seed-running! run-scopes! await-headroom!]}
    raw-list opts]
   (let [claims (or (:queue-claims opts) {})
         legacy? (empty? claims)
         jobs*  (atom (mapv (fn [pid]
                              {:project-id pid :scan-id (get claims pid)})
                            raw-list))]
     (try
       ;; A cancellation tombstone or a newer scan id removes the old dispatch
       ;; before it can even expand a workspace.
       (let [active-raw (if legacy?
                          raw-list
                          (filterv #(queue-active? % (get claims %)) raw-list))]
         (when (seq active-raw)
           (let [expanded   (expand-scope-list active-raw)
                 raw-set    (set active-raw)
                 jobs       (reduce
                             (fn [acc pid]
                               (cond
                                 (contains? raw-set pid)
                                 (if (or legacy?
                                         (queue-active? pid (get claims pid)))
                                   (conj acc {:project-id pid
                                              :scan-id (get claims pid)})
                                   acc)

                                 (scan-in-flight? pid)
                                 acc

                                 :else
                                 (let [queued (mark-scheduled! pid)]
                                   (conj acc {:project-id pid
                                              :scan-id (:scan-id queued)}))))
                             [] expanded)
                 n          (count jobs)
                 scan-opts  (dissoc opts :queue-claims)]
             (reset! jobs* jobs)
             ;; Parent ownership is checked by mark-fanned-out!, so a cancel
             ;; racing workspace expansion cannot resurrect the queue.
             (doseq [scope active-raw]
               (when-not (some #{scope} expanded)
                 (mark-fanned-out! scope (get claims scope) expanded)))
             (when (seq jobs)
               (verify-carto-backend! (:project-id (first jobs)))
               ;; Publish the entire queue before claiming its head.
               (doseq [[idx {:keys [project-id scan-id]}]
                       (map-indexed vector jobs)]
                 (when scan-id
                   (mark-queue-position! project-id scan-id (inc idx) n))
                 (scan/mark-queued! project-id (inc idx) n))
               (let [stop-heartbeat!
                     (start-queue-heartbeat!
                      sstate/touch-worker-seen! jobs
                      (heartbeat-interval-ms (sstate/queue-timeout-ms))
                      (Thread/currentThread))]
                 (try
                   ;; Heap admission must precede the claim: a throttled scope
                   ;; is still cancellable and the queue heartbeat covers it.
                   ;; Claim immediately before handing an admitted scope to
                   ;; the scan loop. A cancellation or timeout makes the claim
                   ;; false; a stale worker cannot overwrite a new identity.
                   (doseq [{:keys [project-id scan-id]} jobs]
                     (if scan-id
                       (do
                         (when await-headroom! (await-headroom! project-id))
                         (when (:claimed? (claim-queued! project-id scan-id))
                           (run-scopes! [project-id]
                                        (cond-> scan-opts await-headroom!
                                          (assoc :heap-admitted? true)))))
                       ;; Compatibility path for direct legacy callers that do
                       ;; not provide queue identities.
                       (do (seed-running! project-id)
                           (run-scopes! [project-id] scan-opts))))
                   (finally (stop-heartbeat!))))))))
       (catch Exception e
         (log/error "carto scan dispatch failed:" (ex-message e))
         (doseq [{:keys [project-id scan-id]} @jobs*]
           (if scan-id
             (fail-queued! project-id scan-id (ex-message e))
             (swap! sstate/scan-state assoc project-id
                    {:status      :error
                     :error       (ex-message e)
                     :finished-at (System/currentTimeMillis)}))))))))

(defn tiers-view
  "Pure. The `:tiers` block a scan dispatch answers with: what each indexing
   tier does for `scope`. `pg` is the polyglot leg's dispatch answer
   (`polyglot.background/dispatch-leg!`), or nil when no leg was dispatched."
  [pg]
  {:clojure  "dispatched"
   :polyglot (cond
               (nil? pg)
               (str "not dispatched: scan runs the Clojure tier only on a scope"
                    " that is not a linked worktree; run `auto` (or scan-polyglot)"
                    " to index non-Clojure sources")

               (= :off (:strategy pg))
               "off: :polyglot off was requested"

               :else
               (str (or (:status pg) "dispatched") " (scan-id " (:scan-id pg)
                    "); its report lands under :polyglot-leg in command='status'"))})

(defn handle-scan*
  "Fire-and-forget scan dispatch: persist a queue identity for every pending
   scope, then submit one background thunk. The persistence barrier precedes
   `submit!`, making immediate status/cancel deterministic. deps:
   {:resolve-scope-list :scan-in-flight? :mark-scheduled! :run-scan-async!
   :submit! :dispatch-polyglot!}.

   `:dispatch-polyglot!` is optional — (fn [scope params] -> leg dispatch
   answer | nil). It runs for every pending scope after the Clojure scan is
   submitted; a non-nil answer rides the response under `:polyglot` (keyed by
   scope on a multi-scope scan), and `:tiers` names what each tier does, so a
   scan never answers as if the Clojure tier were the whole index. A throw
   reads as nil: the polyglot leg never fails the Clojure dispatch.

   `:force` (or `:force?`) in params bypasses the per-scope delta gate, so an
   unchanged scope is rebuilt from scratch — the repair path for a corrupt or
   partially-written index."
  [{:keys [resolve-scope-list scan-in-flight? mark-scheduled! run-scan-async!
           submit! dispatch-polyglot!]}
   params]
  (let [raw-list (resolve-scope-list params)
        multi?   (or (boolean (:scopes params))
                     (> (count raw-list) 1))
        forced?  (boolean (or (:force params) (:force? params)))
        running  (filterv scan-in-flight? raw-list)
        pending  (filterv (complement scan-in-flight?) raw-list)]
    (cond
      ;; Nothing to do — every requested scope already scheduled or running.
      (empty? pending)
      (text-result
       (cond-> {:command "scan"
                :status  "running"
                :message (str "Scan already in progress for "
                              (str/join ", " running)
                              ". Use command='status' to check progress.")}
         multi?       (assoc :scopes raw-list :running running)
         (not multi?) (assoc :scope  (first raw-list))))

      :else
      (let [queued       (mapv (fn [scope]
                                 [scope (mark-scheduled! scope)])
                               pending)
            queue-claims (into {} (map (fn [[scope state]]
                                         [scope (:scan-id state)]))
                               queued)
            submit!      (or submit! future-call)
            _            (submit! #(run-scan-async! pending {:force? forced?
                                                             :queue-claims queue-claims}))
            legs         (into {}
                               (keep (fn [scope]
                                       (when-let [pg (when dispatch-polyglot!
                                                       (r/rescue nil (dispatch-polyglot! scope params)))]
                                         [scope pg])))
                               pending)]
        (text-result
         (cond-> {:command "scan"
                  :status  "started"
                  :forced  forced?}
           multi?       (assoc :scopes  pending
                               :scan-ids queue-claims
                               :skipped running
                               :tiers (into {} (map (fn [s] [s (tiers-view (get legs s))])) pending)
                               :message (str "Multi-scope scan dispatched for "
                                             (count pending) " scope(s)"
                                             (when (seq running)
                                               (str " (skipped "
                                                    (count running)
                                                    " already in flight)"))
                                             ". Use command='status' with each scope to check progress."))
           (and multi? (seq legs)) (assoc :polyglot legs)
           (not multi?) (assoc :scope   (first pending)
                               :scan-id (get queue-claims (first pending))
                               :tiers   (tiers-view (get legs (first pending)))
                               :message (str "Scan dispatched for " (first pending)
                                             ". Use command='status' to check progress."))
           (and (not multi?) (get legs (first pending)))
           (assoc :polyglot (get legs (first pending)))))))))
