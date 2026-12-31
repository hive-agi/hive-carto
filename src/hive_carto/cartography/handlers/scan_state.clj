;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.scan-state
  "The async scan-state atom + its KG-backed persistence.

   The atom is the truth; the KG (:carto slot) is a best-effort durability
   mirror so state survives JVM restarts. The symbol->fn resolver is
   INSTALLED as a var by the owning handler ns (install-resolver!) and
   invoked at call time, so test redefs of that var stay visible here."
  (:require [clojure.edn :as edn]
            [hive-carto.cartography.handlers.scan-state-store :as sss]
            [hive-dsl.result :as r]
            [hive-weave.safe :as safe]
            [malli.core :as m]
            [hive-spi.log.ports :as log]
            [hive-carto.cartography.config :as carto-config]
            [hive-carto.cartography.slots :as slots]
            [hive-carto.cartography.handlers.worker-liveness :as liveness])
  (:import (java.util UUID)))

(defonce scan-state
  (atom {}))

(def default-queue-timeout-ms
  "Maximum time a scan may wait for worker claim before timing out."
  (* 5 60 1000))

(def QueueState
  "Durable state written before a scan is submitted to the worker."
  [:map {:closed true}
   [:status [:= :queued]]
   [:scan-id [:string {:min 1}]]
   [:queued-at nat-int?]
   [:queue-timeout-ms pos-int?]
   [:queue-position {:optional true} pos-int?]
   [:queue-total {:optional true} pos-int?]
   [:worker-seen-at {:optional true} nat-int?]])

(def ClaimResult
  "Result of atomically attempting to claim one queued scan."
  [:map {:closed true}
   [:claimed? :boolean]
   [:reason [:enum :claimed :missing :superseded :not-queued :timed-out]]
   [:state {:optional true} map?]])

(defn queue-timeout-ms
  "Configured queue-claim timeout. System property wins over environment."
  []
  (let [raw (or (System/getProperty "hive.carto.scan.queue.timeout-ms")
                (System/getenv "HIVE_CARTO_SCAN_QUEUE_TIMEOUT_MS"))]
    (or (when raw
          (r/rescue nil
                    (let [parsed (Long/parseLong raw)]
                      (when (pos? parsed) parsed))))
        default-queue-timeout-ms)))

(defn new-queue-state
  "Create the durable identity stamped before worker submission."
  ([queued-at]
   (new-queue-state (str (UUID/randomUUID)) queued-at (queue-timeout-ms)))
  ([scan-id queued-at timeout-ms]
   {:status           :queued
    :scan-id          scan-id
    :queued-at        queued-at
    :queue-timeout-ms timeout-ms}))

(m/=> new-queue-state
      [:function
       [:=> [:cat nat-int?] QueueState]
       [:=> [:cat [:string {:min 1}] nat-int? pos-int?] QueueState]])

(defn queue-age-ms
  "Non-negative queue age, or nil for states without a queue timestamp."
  [state now-ms]
  (when-let [queued-at (or (:queued-at state) (:scheduled-at state))]
    (max 0 (- now-ms queued-at))))

(defn worker-silent-ms
  "How long the worker owning `state` has been SILENT, in ms.

   Measured from `:worker-seen-at` once the worker has spoken, and from the
   queue timestamp before that — so a queue nobody ever claimed is silent from
   birth, which is the behaviour the age-based timeout already had.

   nil for a state carrying no queue timestamp at all."
  [state now-ms]
  (when-let [since (or (:worker-seen-at state)
                       (:queued-at state)
                       (:scheduled-at state))]
    (max 0 (- now-ms since))))

(m/=> queue-age-ms [:=> [:cat map? int?] [:maybe nat-int?]])

(defn queue-stale?
  "True when the worker owning a queued state has been silent for that state's
   own claim timeout.

   RECENCY, not presence. This used to read `:worker-seen-at` as a mere flag:
   `(and (nil? (:worker-seen-at state)) ...)`. `mark-queue-position!` stamps
   that field at enqueue time to report queue position, so on the mainline
   path it was ALWAYS set and the timeout was dead code — once a worker had
   acknowledged a queue even once, nothing could ever recover it. That is what
   made a wedged scan permanent rather than merely slow.

   The \"a worker-owned serial queue must not time out behind a long scope\"
   guarantee survives because the dispatch now BEATS: while it lives it
   refreshes `:worker-seen-at` for every job still queued, so a queue waiting
   behind a long scope keeps looking alive. A dispatch that DIED stops
   beating, and its queue becomes recoverable. One state no longer has to mean
   both 'worker busy' and 'worker dead'."
  [state now-ms]
  (let [silent  (worker-silent-ms state now-ms)
        timeout (or (:queue-timeout-ms state) default-queue-timeout-ms)]
    (boolean (and (number? silent) (>= silent timeout)))))

(m/=> queue-stale? [:=> [:cat map? int?] :boolean])

(defonce ^:private resolver
  ;; Holds the VAR of the injected symbol->fn resolver (nil until installed).
  (atom nil))

(defn install-resolver!
  "Install the symbol->fn resolver VAR (e.g. #'handlers.core/resolve-fn).
   Invoked through the var at call time so with-redefs on it propagates."
  [resolver-var]
  (reset! resolver resolver-var))

(defn resolvef
  "Resolve `sym` through the installed resolver var; nil when none installed
   or the symbol is unresolvable."
  [sym]
  (when-let [v @resolver]
    (v sym)))

(defn- state-tags
  "Tag vector pinning a scan-state snippet to its project-id slot.
   Retained for back-compat with the carto-facade stub shape; the KG-backed
   stub keys directly off :carto.scan-state/project-id and ignores tags."
  [project-id]
  ["carto" "scan-state" (str "pid:" project-id)])

(defn- scan-state-timestamp
  "Return ordering timestamp for a scan-state row."
  [state]
  (some #(get state %) [:updated-at :finished-at :interrupted-at :started-at
                        :claimed-at :queued-at :scheduled-at]))

(defn- newer-scan-state
  "Choose newer of two optional scan-state rows."
  [left right]
  (cond
    (nil? left) right
    (nil? right) left
    (> (long (or (scan-state-timestamp right) 0))
       (long (or (scan-state-timestamp left) 0))) right
    :else left))

(defn- scan-state-coherence-warning
  "Return live-vs-persisted status mismatch data, or nil."
  [live stored chosen]
  (when (and live stored (not= (:status live) (:status stored)))
    {:live-status      (:status live)
     :persisted-status (:status stored)
     :chosen-status    (:status chosen)}))

(defn persist-state!*
  "Testable form. Upsert one entry per project-id via the supplied stub.

   Stub shape (mirrors carto-facade surface):
     :query   (fn [{:keys [tags project-id]}] -> [entry])
     :add!    (fn [entry] -> id)
     :delete! (fn [id]    -> nil)

   Old entries with the same tags are deleted before the new one is added,
   so the slot holds at most one snippet per project-id (never duplicates)."
  [stub project-id state-map]
  (let [tags     (state-tags project-id)
        existing ((:query stub) {:tags tags :project-id project-id})]
    (doseq [e existing] ((:delete! stub) (:id e)))
    ((:add! stub) {:type       "snippet"
                   :content    (pr-str state-map)
                   :tags       tags
                   :duration   "long"
                   :project-id project-id})))

(defn hydrate-state!*
  "Read live + persisted scan-state and return one status row."
  [stub project-id]
  (let [live    (get @scan-state project-id)
        tags    (state-tags project-id)
        entries ((:query stub) {:tags tags :project-id project-id})
        content (:content (first entries))
        stored  (when content
                  (r/rescue nil (edn/read-string content)))
        chosen  (newer-scan-state live stored)
        warning (scan-state-coherence-warning live stored chosen)
        result  (cond-> chosen warning (assoc :coherence-warning warning))]
    (when (and result (not= live result))
      (swap! scan-state assoc project-id result))
    result))

(defn dispatch-event!
  "Best-effort hive-events dispatch. Swallows resolve failures so the
   carto path stays alive when hive-events isn't loaded (e.g. tests)."
  [ev]
  (when-let [d (resolvef 'hive.events/dispatch-sync)]
    (r/rescue nil (d ev))))

(defn resolve-scan-state-kg-fns
  "Resolve the slot-aware KG fns the carto scan-state writer needs.
   Routes through the :carto slot (Datalevin in production) so writes
   bypass datahike+konserve filestore.

   Returns Result — {:ok {:query :transact :pull}} when a store provides all
   four capabilities, {:err :scan-state/kg-fns-missing ...} otherwise."
  []
  (let [slots-ns (slots/slot-fn :store)
        q        (slots/slot-fn :query)
        t        (slots/slot-fn :transact!)
        p        (slots/slot-fn :pull-entity)
        missing (cond-> #{} (not slots-ns) (conj :slots-ns)
                        (not q)        (conj :query)
                        (not t)        (conj :transact)
                        (not p)        (conj :pull))]
    (if (empty? missing)
      ;; Bind the :carto slot at resolution time so call sites stay
      ;; slot-agnostic and downstream stub code is unchanged.
      {:ok {:query    (fn [query-form & inputs]
                        (if (seq inputs)
                          (q :carto query-form (vec inputs))
                          (q :carto query-form)))
            :transact (fn [tx-data] (t :carto tx-data))
            :pull     (fn [pattern eid] (p :carto pattern eid))}}
      {:err  :scan-state/kg-fns-missing
       :data {:missing missing}})))

(defn report-stub-unresolvable!
  "Log + dispatch :carto/stub-unresolvable when KG fns aren't loadable."
  [missing]
  (log/warn "carto kg-stub unresolvable:" missing)
  (dispatch-event! [:carto/stub-unresolvable {:missing missing}]))

(defn kg-stub
  "Build a carto-facade-shaped stub backed by the KG connection
   (datahike default; whatever `:services.kg.backend` resolves to).
   Returns nil when the connection ns isn't loaded — scan still
   works, but state does not survive JVM restarts."
  []
  (let [resolved (resolve-scan-state-kg-fns)]
    (if (r/ok? resolved)
      (sss/make-kg-scan-state-stub (:ok resolved))
      (do (report-stub-unresolvable! (-> resolved :data :missing))
          nil))))

(defn persist-state!
  "Persist via the live KG backend. Returns Result — {:ok state-map} on
   success (or no-op when KG is unavailable),
   {:err :carto/persist-failed :data {:project-id :reason}} on exception.
   Failures dispatch :carto/persist-failed but do NOT throw — scan
   lifecycle stays alive."
  [project-id state-map]
  (try
    (when-let [stub (kg-stub)]
      (persist-state!* stub project-id state-map))
    {:ok state-map}
    (catch Exception e
      (let [msg (ex-message e)]
        (log/error "Failed to persist carto scan-state for"
                   project-id ":" msg)
        (dispatch-event! [:carto/persist-failed
                          {:project-id project-id :error msg}])
        {:err :carto/persist-failed
         :data {:project-id project-id :reason msg}}))))

(defn hydrate-state!
  "Hydrate via the live KG backend. Falls back to atom-only read if the
   connection ns isn't loaded."
  [project-id]
  (or (get @scan-state project-id)
      (when-let [stub (kg-stub)]
        (hydrate-state!* stub project-id))))

(def ^:private persist-timeout-ms
  "Hard ceiling on a single persist-state! invocation. LMDB writes complete
   in <100ms under normal load; anything past this bound is contention,
   filesystem stall, or a wedged store — none of which a synchronous caller
   should wait on. finalize-scope! returns inside this budget either way."
  5000)

(defn stamp-degraded!
  "Patch `:last-persist-error` into scan-state for `project-id` and emit
   a WARN log. Caller decides what counts as a degraded persist."
  [project-id reason]
  (log/warn "carto persist degraded for" project-id ":" reason)
  (swap! scan-state update project-id
         (fn [s] (assoc s :last-persist-error reason))))

(defn persist-and-stamp!*
  "Run `persist-fn` (pid state-map -> Result) with a bounded timeout and
   stamp degraded-state on failure or timeout. Never throws — the atom is
   the truth, the KG is a best-effort durability mirror. Returns the
   persist result on success, or a `{:err tag :data {...}}` map on the
   degraded path. The persist fn is injected so callers can route it
   through a redef-able var."
  [persist-fn project-id state-map]
  (let [outcome (safe/safe-future {:timeout-ms persist-timeout-ms
                                   :name (str "carto/persist:" project-id)}
                                  (persist-fn project-id state-map))
        r (if (r/ok? outcome)
            (or (:ok outcome) {})
            ;; safe-future err shape: {:error tag :timeout-ms N | :message s ...}
            {:err  (:error outcome)
             :data (dissoc outcome :error)})]
    (when (:err r)
      (stamp-degraded! project-id
                       (or (get-in r [:data :message])
                           (when-let [tms (get-in r [:data :timeout-ms])]
                             (str "persist timed out after " tms "ms"))
                           (name (:err r)))))
    r))

(defn persist-and-stamp!
  "persist-and-stamp!* over this ns's own persist-state!."
  [project-id state-map]
  (persist-and-stamp!* persist-state! project-id state-map))

(defn scan-running? [project-id]
  (= :running (:status (hydrate-state! project-id))))

(defn recover-stale-queue!
  "Conditionally time out a queue that has exceeded its claim deadline.
   Returns the timed-out state when recovery won the CAS, else nil."
  ([project-id]
   (recover-stale-queue! project-id (System/currentTimeMillis)))
  ([project-id now-ms]
   (loop []
     (let [snapshot @scan-state
           state    (get snapshot project-id)]
       (if-not (and (#{:queued :scheduled} (:status state))
                    (queue-stale? state now-ms))
         nil
         (let [timed-out (assoc state
                                :status :timed-out
                                :finished-at now-ms
                                :error "Scan queue timed out before worker claim")]
           (if (compare-and-set! scan-state snapshot
                                 (assoc snapshot project-id timed-out))
             (do (persist-and-stamp! project-id timed-out) timed-out)
             (recur))))))))

(defn recover-dead-worker!
  "Watchdog for a CLAIMED scan whose worker stopped reporting. Moves the claim
   to terminal `:error` when `liveness/worker-dead?` holds, so the slot reads
   as free and a new dispatch can run. Returns the terminal state when this
   call won the CAS, else nil (no state, not claimed, worker alive, or
   another caller recovered it first).

   `scan-id` (optional) is an ABA guard: it never reaps a newer dispatch."
  ([project-id]
   (recover-dead-worker! project-id nil (System/currentTimeMillis)))
  ([project-id scan-id now-ms]
   (let [outcome (liveness/reap-dead-worker!*
                  scan-state persist-and-stamp! project-id scan-id now-ms
                  default-queue-timeout-ms :recover)]
     (when (:reaped? outcome)
       (log/warn "carto: claimed scan worker silent past its timeout, recovered"
                 project-id)
       (:state outcome)))))

(defn scan-in-flight?
  "Cheap in-memory check — true while queued, claimed, or running.
   Atom-only (no KG hydrate). Used by `handle-scan` for
   dedup so a fire-and-forget dispatch does not pay N× KG round-trips
   to filter already-pending scopes.

   A claimed or running scan whose worker has stopped reporting past its
   timeout (`liveness/worker-dead?`) is NOT in flight: it is recovered to a
   terminal state and the scope can be dispatched again.

   For workspace scopes that have already fanned out, treats the
   workspace as in-flight while any child is still `:running` —
   prevents re-firing a duplicate scan against children that are
   actively scanning. Once every child has reached a terminal state,
   a fresh dispatch is allowed (re-scan workflow)."
  [project-id]
  (let [state (get @scan-state project-id)]
    (case (:status state)
      (:queued :scheduled)
      (if (queue-stale? state (System/currentTimeMillis))
        (do (recover-stale-queue! project-id) false)
        true)

      (:claimed :running)
      (if (liveness/worker-dead? state (System/currentTimeMillis)
                                 default-queue-timeout-ms)
        (do (recover-dead-worker! project-id) false)
        true)

      :fanned-out (boolean
                   (some #(#{:queued :scheduled :claimed :running}
                           (:status (get @scan-state %)))
                         (:children state)))
      false)))

(defn mark-scheduled!
  "Persist a uniquely identified `:queued` state before worker submission.
   The historical name remains as a compatibility seam for handler tests."
  [project-id]
  (let [queued (new-queue-state (System/currentTimeMillis))]
    (swap! scan-state assoc project-id queued)
    (let [persisted (persist-and-stamp! project-id queued)]
      (when (:err persisted)
        (throw (ex-info "Cannot submit scan without durable queue state"
                        {:project-id project-id
                         :scan-id (:scan-id queued)
                         :persist-error persisted}))))
    queued))

(defn claim-if-idle!*
  "Atomically install a queued identity only when this scope is idle.
   Stale queued states may be replaced; claimed/running states and active
   fan-out children are never replaced. Returns nil on refusal."
  [state* project-id project-dir now-ms]
  (loop []
    (let [snapshot @state*
          state (get snapshot project-id)
          busy? (case (:status state)
                  (:queued :scheduled) (not (queue-stale? state now-ms))
                  (:claimed :running) true
                  :fanned-out (boolean
                               (some #(#{:queued :scheduled :claimed :running}
                                       (:status (get snapshot %)))
                                     (:children state)))
                  false)]
      (if busy?
        nil
        (let [queued (with-meta
                       (assoc (new-queue-state now-ms) :project-dir project-dir)
                       {:previous state})]
          (if (compare-and-set! state* snapshot (assoc snapshot project-id queued))
            queued
            (recur)))))))

(defn claim-if-idle!**
  "Reserve a scan through injected state and durability ports. A failed write
   compensates the matching KG identity before releasing the atom claim."
  [state* persist! rollback! project-id project-dir now-ms]
  (when-let [queued (claim-if-idle!* state* project-id project-dir now-ms)]
    (let [previous (:previous (meta queued))
          persisted (try (persist! project-id queued)
                         (catch Exception e {:err :persist-exception :data e}))]
      (when (:err persisted)
        (let [rollback-error (try (rollback! project-id (:scan-id queued) previous)
                                  nil
                                  (catch Exception e e))]
          (swap! state*
                 (fn [states]
                   (if (= (:scan-id queued) (get-in states [project-id :scan-id]))
                     (if rollback-error
                       (assoc states project-id
                              (assoc queued :status :error :error "Claim rollback failed"))
                       (if previous (assoc states project-id previous)
                           (dissoc states project-id)))
                     states)))
          (throw (ex-info "Cannot submit scan without durable queue state"
                          {:project-id project-id :scan-id (:scan-id queued)
                           :persist-error persisted}
                          rollback-error))))
      queued)))

(defn claim-if-idle!
  "Reserve a scan before submission using one CAS and mirror the winner to KG.
   A refused dispatch does not mutate either store. A failed durability write
   rolls back only its own identity, so it cannot erase another scan."
  [project-id project-dir]
  (locking scan-state
    (claim-if-idle!** scan-state persist-and-stamp!
                     (fn [pid sid previous]
                       (let [resolved (resolve-scan-state-kg-fns)]
                         (when (:err resolved)
                           (throw (ex-info "KG unavailable for claim rollback" resolved)))
                         (sss/rollback-claim!* (:ok resolved) pid sid previous)))
                     project-id project-dir (System/currentTimeMillis))))

(defn claim-queued!*
  "Atomically claim `scan-id`, or leave the current state untouched.
   A stale queue becomes terminal `:timed-out`. Pure persistence seam: this
   function mutates only `state*`; `claim-queued!` mirrors transitions."
  [state* project-id scan-id now-ms]
  (loop []
    (let [snapshot @state*
          state    (get snapshot project-id)]
      (cond
        (nil? state)
        {:claimed? false :reason :missing}

        (not= scan-id (:scan-id state))
        {:claimed? false :reason :superseded}

        (not (#{:queued :scheduled} (:status state)))
        {:claimed? false :reason :not-queued :state state}

        :else
        (let [stale? (queue-stale? state now-ms)
              next   (if stale?
                       (assoc state
                              :status :timed-out
                              :finished-at now-ms
                              :error "Scan queue timed out before worker claim")
                       (assoc state
                              :status :running
                              :claimed-at now-ms
                              :started-at now-ms))
              result (if stale?
                       {:claimed? false :reason :timed-out :state next}
                       {:claimed? true :reason :claimed :state next})]
          (if (compare-and-set! state* snapshot (assoc snapshot project-id next))
            result
            (recur)))))))

(m/=> claim-queued!*
      [:=> [:cat any? any? [:string {:min 1}] int?] ClaimResult])

(defn claim-queued!
  "Claim one queue identity and durably mirror claimed/timed-out state."
  [project-id scan-id]
  (let [result (claim-queued!* scan-state project-id scan-id
                               (System/currentTimeMillis))]
    (when-let [state (:state result)]
      (when (#{:running :timed-out} (:status state))
        (persist-and-stamp! project-id state)))
    result))

(defn queue-active?
  "True only while `scan-id` still owns the queue slot."
  [project-id scan-id]
  (let [state (get @scan-state project-id)]
    (and (= scan-id (:scan-id state))
         (#{:queued :scheduled} (:status state)))))

(m/=> queue-active? [:=> [:cat any? [:string {:min 1}]] :boolean])

(defn mark-queue-position!
  "Conditionally persist queue position for the still-owning scan id."
  [project-id scan-id position total]
  (loop []
    (let [snapshot @scan-state
          state    (get snapshot project-id)]
      (if-not (and (= scan-id (:scan-id state))
                   (#{:queued :scheduled} (:status state)))
        nil
        (let [queued (assoc state
                            :status :queued
                            :queue-position position
                            :queue-total total
                            :worker-seen-at (System/currentTimeMillis))]
          (if (compare-and-set! scan-state snapshot
                                (assoc snapshot project-id queued))
            (do (persist-and-stamp! project-id queued) queued)
            (recur)))))))

(defn touch-worker-seen!
  "Refresh `:worker-seen-at` for the still-owning `scan-id`, IN MEMORY ONLY.
   Returns the refreshed state, or nil when `scan-id` no longer owns the slot
   or the job has reached a terminal state.

   Beats QUEUED and CLAIMED jobs alike. The claimed half is what makes
   `liveness/worker-dead?` mean something: while the dispatch lives it keeps
   a running scan's `:worker-seen-at` fresh, and when the worker dies the beat
   stops with it, so the silence is measurable.

   Deliberately NOT `mark-queue-position!`, which persists. A heartbeat that
   persisted would write one durable row per queued job per beat — for a
   150-project workspace, thousands of writes over one scan, into the very
   store the scan is already saturating.

   Nothing needs the durable copy: `recover-stale-queue!` and
   `recover-dead-worker!` read the in-memory atom, and a restart marks every
   in-flight row `:interrupted` regardless of how recent its heartbeat was."
  [project-id scan-id now-ms]
  (loop []
    (let [snapshot @scan-state
          state    (get snapshot project-id)]
      (when (and (= scan-id (:scan-id state))
                 (#{:queued :scheduled :claimed :running} (:status state)))
        (let [touched (assoc state :worker-seen-at now-ms)]
          (if (compare-and-set! scan-state snapshot
                                (assoc snapshot project-id touched))
            touched
            (recur)))))))

(defn cancel-queued!*
  "Atomically tombstone a pending queue identity. A stale worker holding the
   old scan id can no longer claim it, even after a newer dispatch arrives.

   A CLAIMED identity is refused (`:already-claimed`) while its worker is
   alive: cancel cannot stop running code. When the worker has stopped
   reporting (`liveness/worker-dead?`) there is nothing left to stop, so the
   claim is tombstoned `:cancelled` and the slot is free for a new dispatch."
  [state* project-id scan-id now-ms]
  (loop []
    (let [snapshot @state*
          state    (get snapshot project-id)]
      (cond
        (nil? state)
        {:cancelled? false :reason :missing}

        (and scan-id (not= scan-id (:scan-id state)))
        {:cancelled? false :reason :superseded :state state}

        (liveness/worker-dead? state now-ms default-queue-timeout-ms)
        (let [cancelled (liveness/terminal-state state now-ms :cancel)]
          (if (compare-and-set! state* snapshot
                                (assoc snapshot project-id cancelled))
            {:cancelled? true :reason :cancelled :state cancelled}
            (recur)))

        (not (#{:queued :scheduled} (:status state)))
        {:cancelled? false :reason :already-claimed :state state}

        :else
        (let [cancelled (assoc state
                               :status :cancelled
                               :cancelled-at now-ms
                               :finished-at now-ms)]
          (if (compare-and-set! state* snapshot
                                (assoc snapshot project-id cancelled))
            {:cancelled? true :reason :cancelled :state cancelled}
            (recur)))))))

(defn cancel-queued!
  "Cancel a queued scan by identity (or the current identity when omitted)
   and durably retain the cancellation tombstone."
  ([project-id]
   (cancel-queued! project-id (:scan-id (hydrate-state! project-id))))
  ([project-id scan-id]
   (let [result (cancel-queued!* scan-state project-id scan-id
                                 (System/currentTimeMillis))]
     (when (:cancelled? result)
       (persist-and-stamp! project-id (:state result)))
     result)))

(defn fail-queued!
  "Conditionally terminate the still-owning queue after dispatch failure."
  [project-id scan-id message]
  (loop []
    (let [snapshot @scan-state
          state    (get snapshot project-id)]
      (if-not (and (= scan-id (:scan-id state))
                   (#{:queued :scheduled} (:status state)))
        nil
        (let [failed (assoc state
                            :status :error
                            :error message
                            :finished-at (System/currentTimeMillis))]
          (if (compare-and-set! scan-state snapshot
                                (assoc snapshot project-id failed))
            (do (persist-and-stamp! project-id failed) failed)
            (recur)))))))

(defn terminalize-failed!*
  "Mark the still-owning queued or running identity terminal after a worker
   failure. Never overwrite cancellation or a newer scan's identity."
  [state* persist! project-id scan-id message]
  (loop []
    (let [snapshot @state*
          state (get snapshot project-id)]
      (when (and (= scan-id (:scan-id state))
                 (#{:queued :scheduled :claimed :running} (:status state)))
        (let [failed (assoc state :status :error :error message
                            :finished-at (System/currentTimeMillis))]
          (if (compare-and-set! state* snapshot (assoc snapshot project-id failed))
            (do (persist! project-id failed) failed)
            (recur)))))))

(defn terminalize-failed!
  "Mirror a failed worker or submission's terminal identity to KG."
  [project-id scan-id message]
  (terminalize-failed!* scan-state persist-and-stamp!
                        project-id scan-id message))

(defn mark-fanned-out!
  "Replace a workspace scope's queue state with durable `:fanned-out`
   once expansion resolves. Children carry the live `:running`/`:done`
   state from this point on."
  ([project-id children]
   (mark-fanned-out! project-id (:scan-id (get @scan-state project-id)) children))
  ([project-id scan-id children]
   (loop []
     (let [snapshot @scan-state
           prior    (get snapshot project-id)]
       (if-not (and (= scan-id (:scan-id prior))
                    (#{:queued :scheduled} (:status prior)))
         nil
         (let [fanned (merge (select-keys prior [:scan-id :queued-at :scheduled-at
                                                 :queue-timeout-ms])
                             {:status      :fanned-out
                              :children    (vec children)
                              :finished-at (System/currentTimeMillis)})]
           (if (compare-and-set! scan-state snapshot
                                 (assoc snapshot project-id fanned))
             (do (persist-and-stamp! project-id fanned) fanned)
             (recur))))))))

(defn- scope-spellings
  "Every project-id spelling `scope` may have been persisted under, via the ONE
   definition in `carto-editing.bridges/scope-bucket`. `[scope]` when that
   bridge is unavailable."
  [scope]
  (or (r/rescue nil
        (when-let [f (resolvef 'hive-carto.carto-editing.bridges/scope-bucket)]
          (seq (f scope))))
      [scope]))

(defn- state-recency
  "Latest epoch-ms `*-at` stamp a scan-state row carries, or 0."
  [state]
  (reduce max 0 (keep (fn [[k v]]
                        (when (and (number? v) (keyword? k)
                                   (.endsWith ^String (name k) "-at"))
                          v))
                      state)))

(defn hydrate-scope-bucket!
  "`[spelling state]` for the freshest scan-state row among every spelling
   `scope` may be persisted under — the resolved raw scope, its canonical
   project-id, and the stored alias bucket — or nil when none has a row.

   A scan dispatched with an absolute path persists under the canonical
   project-id, so a single-spelling read keyed by the path answers nil for a
   scope that was just scanned."
  [scope]
  (let [resolved  (carto-config/resolve-scope-or-pwd scope)
        spellings (distinct (concat [resolved (carto-config/canonical-project-id resolved)]
                                    (scope-spellings resolved)))]
    (some->> spellings
             (keep (fn [spelling]
                     (when-let [state (hydrate-state! spelling)]
                       [spelling state])))
             seq
             (apply max-key (comp state-recency second)))))

(defn scan-state-snapshot
  "Public read-only snapshot of scan state for a given scope.
   Returns the state map or nil if no scan has been recorded.
   Hydrates from the KG backend on first read after JVM restart so
   catchup's last-scan-ts survives reboots.
   Used by catchup carto-status block for at-a-glance health.

   Reads the whole SCOPE BUCKET via `hydrate-scope-bucket!`, not one
   spelling."
  [scope]
  (second (hydrate-scope-bucket! scope)))

(defn clear-scan-state!
  "Retract the persisted scan-state row for `project-id` (if any) and
   dissoc the in-memory atom slot. Idempotent: safe to call when no
   scan has ever run for this scope. Returns {:cleared boolean :eid id|nil}.

   Public so the scan layer can reset dual-persisted scan-state after
   widening a project's source roots (reached via the late-bound bridge to
   avoid the scan<->handlers require cycle)."
  [project-id]
  (let [resolved (resolve-scan-state-kg-fns)
        live?    (contains? @scan-state project-id)
        eid      (when (r/ok? resolved)
                   (sss/find-scan-state-eid (-> resolved :ok :query) project-id))]
    (when (and eid (r/ok? resolved))
      (r/rescue nil ((-> resolved :ok :transact) [[:db.fn/retractEntity eid]])))
    (swap! scan-state dissoc project-id)
    {:cleared (boolean (or live? eid)) :eid eid}))

(defn orphan->interrupted
  "Terminal state for an in-flight row that outlived its process.
   Keeps every prior key, stamps :status :interrupted and :interrupted-at.
   Never stamps :finished-at — the scan's end time was never observed."
  [state detected-at-ms]
  (assoc state
         :status :interrupted
         :interrupted-from (:status state)
         :interrupted-at detected-at-ms))

(def ^:private orphan-statuses
  #{:queued :scheduled :claimed :running})

(defn reconcile-orphan-scan-states!*
  "Testable form. deps: {:query :persist! :detected-at}.
   Marks every persisted in-flight row `:interrupted` in the atom and through
   `persist!`. Returns {:interrupted [{:eid :pid} ...] :scanned N}."
  [{:keys [query persist! detected-at]}]
  (let [rows (r/rescue []
                       (query '[:find ?e ?pid ?content
                                :in $
                                :where [?e :carto.scan-state/project-id ?pid]
                                [?e :carto.scan-state/content ?content]]))
        orphans (->> rows
                     (keep (fn [[eid pid content]]
                             (let [parsed (r/rescue nil (edn/read-string content))]
                               (when (orphan-statuses (:status parsed))
                                 {:eid eid :pid pid :state parsed})))))]
    (doseq [{:keys [pid state]} orphans]
      (let [interrupted (orphan->interrupted state detected-at)]
        (swap! scan-state assoc pid interrupted)
        (r/rescue nil (persist! pid interrupted))))
    (when (seq orphans)
      (log/info "carto: marked" (count orphans)
                "orphan in-flight scan-state row(s) :interrupted on boot"
                {:pids (mapv :pid orphans)}))
    {:interrupted (mapv #(dissoc % :state) orphans)
     :scanned (count rows)}))

(defn reconcile-orphan-scan-states!
  "Boot-time reconciliation: mark every persisted in-flight scan-state row
   (`:queued`, legacy `:scheduled`, `:claimed`, or `:running`) `:interrupted`.

   An in-flight row that survived a process boundary is an orphan by
   construction — `scan/progress` is in-memory only, so no live future can
   match the persisted state.

   The row is REWRITTEN, not retracted. Retracting leaves `status` reporting
   \"No scan has been run for this scope\", which a caller cannot tell apart
   from a scope nobody ever scanned — so a scan that DIED reads as a scan
   that never STARTED. `:interrupted` is terminal, so `scan-in-flight?`
   still permits a fresh scan.

   Wire from addon init / hive-knowledge boot hook. Idempotent. Returns
   {:interrupted [{:eid :pid} ...] :scanned N} so init logs are auditable."
  []
  (let [resolved (resolve-scan-state-kg-fns)]
    (if (r/err? resolved)
      (do (report-stub-unresolvable! (-> resolved :data :missing))
          {:interrupted [] :scanned 0 :error :kg-fns-missing})
      (reconcile-orphan-scan-states!*
       {:query (:query (:ok resolved))
        :persist! persist-state!
        :detected-at (System/currentTimeMillis)}))))
