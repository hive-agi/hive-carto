;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.sync
  "Incremental sync handler: re-scan changed files, update hashes, reconcile
   stale snippets/edges. The scan-finished emitter is injected so the owning
   handler ns can route it through its redef-able var."
  (:require [clojure.string :as str]
            [hive-carto.cartography.coalesce :as coalesce]
            [hive-carto.cartography.config :as carto-config]
            [hive-carto.cartography.handlers.common :refer [text-result]]
            [hive-carto.cartography.query :as query]
            [hive-carto.cartography.reconcile :as reconcile]
            [hive-carto.cartography.reconcile.edges :as reconcile-edges]
            [hive-carto.cartography.scan :as scan]
            [hive-carto.cartography.baseline :as baseline]
            [hive-carto.cartography.scan.universe :as universe]
            [hive-carto.cartography.worktree :as wt]
            [hive-carto.cartography.worktree-enter :as wt-enter]
            [hive-carto.cartography.handlers.scan-state :as sstate]
            [hive-carto.cartography.handlers.scan-state-store :as sss]
            [hive-dsl.result :as r]
            [hive-carto.carto-editing.reprojection-owed :as owed]
            [hive-carto.cartography.scan.discovery :as discovery]))

(defn remembered-scan-states
  "Every scan-state row this JVM remembers, as [[key state] ...]: the
   persisted :carto-slot mirror with the in-memory atom laid over it, since
   the atom is the truth. Only the persisted rows when no atom slot exists."
  []
  (let [resolved (sstate/resolve-scan-state-kg-fns)
        stored   (if (r/ok? resolved)
                   (sss/read-scan-states (-> resolved :ok :query))
                   {})]
    (vec (merge stored @sstate/scan-state))))

(defn retire-report!
  "The dead-worktree retirement every entry point owes a main checkout, sync
   AND scan: the worktree scopes of `project-id` (rooted at `project-dir`)
   that git says are gone, REPORTED through `worktree-enter/retire-candidates!`
   over the remembered scan-state. Purges nothing: only `carto worktree-reap`
   acts, copy-first and on request.

   A worktree scope, or a root without a `.git` directory, has no linked
   worktrees and so nothing to report (and no registry failure either).
   Never throws: a failed report comes back under `:error`.

   Returns {:retire-candidates [scope-id] :retire-deferred [scope-id]
   :retire-renamed [scope-id] (:error e)?}."
  [project-id project-dir]
  (let [none   {:retire-candidates [] :retire-deferred [] :retire-renamed []}
        report (if (or (wt/worktree-scope-id? project-id)
                       (not (.isDirectory (java.io.File. (str project-dir) ".git"))))
                 none
                 (r/rescue (assoc none :error :retire-report-failed)
                   (wt-enter/retire-candidates! {:scan-states-fn remembered-scan-states}
                                                {:main-dir  project-dir
                                                 :parent-id project-id})))
        scopes (fn [k] (vec (distinct (map :scope-id (get report k)))))]
    (cond-> {:retire-candidates (scopes :retire-candidates)
             :retire-deferred   (scopes :retire-deferred)
             :retire-renamed    (scopes :retire-renamed)}
      (:error report) (assoc :error (:error report)))))

(defn- reap-universe!
  "The index hygiene a sync owes BEFORE it routes, so no route can skip it:
     - the rows this scope holds for files under its root that its universe
       rejects, as `stale` names them (`:foreign-files`), are retracted
       (`universe/reap-foreign-files!`), keeping every qn an owned file
       declares; the owned files to rescan come back as `:rescan`;
     - the rows this scope holds for files OUTSIDE its root (and outside the
       main checkout a worktree inherits from), as `stale` names them
       (`:outside-files`), are retracted (`universe/reap-outside-root-files!`)
       and counted under `:outside-files`;
     - for a main checkout, the worktree scopes git says are gone are
       REPORTED by `retire-report!`, the same report a scan makes:
       `:retire-candidates`, `:retire-deferred`, `:retire-renamed`. A sync
       never purges another scope; `carto worktree-reap` does, copy-first
       and on request.
   Never throws: a hygiene pass that fails is reported under `:error`, never
   fails the sync."
  [project-id project-dir stale]
  (let [foreign (r/rescue {:foreign-files 0 :retracted 0 :edges-retracted 0
                           :hash-rows 0 :rescan [] :deferred 0 :error :foreign-reap-failed}
                  (universe/reap-foreign-files! project-id project-dir
                                                (:foreign-files stale)))
        outside (r/rescue {:outside-files 0 :retracted 0 :edges-retracted 0
                           :hash-rows 0 :error :outside-reap-failed}
                  (universe/reap-outside-root-files!
                   project-id project-dir
                   (:main-dir (carto-config/worktree-of-path project-dir))
                   (:outside-files stale)))
        report  (retire-report! project-id project-dir)
        error   (or (:error report) (:error outside))]
    (cond-> (merge foreign
                   (dissoc report :error)
                   {:retracted       (+ (long (:retracted foreign 0)) (long (:retracted outside 0)))
                    :edges-retracted (+ (long (:edges-retracted foreign 0))
                                        (long (:edges-retracted outside 0)))
                    :hash-rows       (+ (long (:hash-rows foreign 0)) (long (:hash-rows outside 0)))})
      (pos? (long (:outside-files outside 0))) (assoc :outside-files (:outside-files outside))
      error (assoc :error error))))

(defn full-scan-escalation
  "Why a sync must escalate to a FULL scan after source-path sync, or nil.
   Pure. (CARTO-SCAN-LATENCY, an earlier bug report.)

   `sp-sync` is scan/sync-source-paths!'s answer, `stale` query-stale's.

   :config-widened always escalates: newly covered roots have no hash rows.
   :stale-dump (the sidecar dump predates .lsp/config.edn or deps.edn, which
   includes NO dump at all) escalated too, and that turned every 2-file sync
   on a scope whose sidecar job was still queued into a whole-scope scan
   (measured 436 s). It only matters when query-stale cannot see added files
   on its own: with :added-detection :ok the filesystem walk already surfaces
   every file the hash store lacks, and the incremental route analyses its
   files with kondo, not the dump. So :stale-dump escalates only when added
   detection is not :ok; the dump refresh it requested still runs."
  [sp-sync stale]
  (when (:changed? sp-sync)
    (let [reason (or (:refreshed sp-sync) :config-widened)]
      (when (or (not= :stale-dump reason)
                (not= :ok (:added-detection stale)))
        reason))))

(defn sync-scope!*
  "Data core of the incremental sync flow: detect changed/deleted files,
   re-scan, update hashes, reconcile. Returns a result map tagged with
   :route — :full-scan (coverage widened, or cold baseline), :no-changes, or
   :incremental — plus :message, route-specific counters and :universe. deps:
   {:emit-fin (pid state -> any), :reconcile-changed-files! (pid files result
   -> map)}.

   Params:
     :scope — project scope (default: hive-mcp)
     :paths — optional seq of file paths force-rescanned regardless of hash
              state (the escape hatch for hash-refreshed-during-propagation
              false negatives).

   Source-path staleness runs BEFORE the no-changes short-circuit
   (kanban 20260629195812): when the sidecar dump predates .lsp/config.edn
   or deps.edn (or the config was just widened), a fresh dump is forced and
   the sync escalates to a FULL scan — newly-covered roots are untracked, so
   query-stale can never surface them.

   Universe hygiene (`reap-universe!`) also runs before routing, since a
   foreign row is invisible to staleness and could never make a sync leave
   :no-changes: the rows of files under the root that the scope universe
   rejects are retracted, and a main checkout reports worktree scopes
   removed outside carto. Every route carries its hygiene report as :universe
   ({:foreign-files :retracted :edges-retracted :hash-rows :rescan :deferred
     :retire-candidates :retire-deferred :retire-renamed}).

   Since D2 that retirement is REPORT-ONLY: a sync never purges another
   scope and clears no scan-state of one. The removed worktree scopes come
   back under :universe as :retire-candidates, :retire-deferred (git still
   registers them) and :retire-renamed, alongside :rescan and :deferred of
   the foreign reap; :retired-scopes, :cleared-states, :retired-rows and
   :retired-edges are no longer produced here. Purging is the explicit,
   dry-run-by-default, copy-first verb `carto worktree-reap`
   (`worktree-reap*`).

   Routing dispatches on `baseline/classify` — the same classifier `carto
   auto` and the scan delta-gate route on, so the three can never disagree.
   A :cold scope (zero tracked hashes) escalates to a full scan: with no
   stored hashes query-stale can classify neither :deleted nor :added, so
   no-changes is UNKNOWABLE rather than true, and the scope can never
   self-heal. Explicit :paths outrank the escalation — a caller-named rescan
   is honoured as given.

   Detection is the union of (a) hash-differs (query-stale) and (b) explicit
   :paths. The deleted set is likewise a union: query-stale's :deleted files
   PLUS the paths `store-hashes!` itself proved missing on disk
   (:deleted-paths). Each drops its hash rows, its snippet entries
   (reconcile/sweep-deleted-files!) so read-form/read-file stop returning
   ghosts, AND every Carto-slot edge incident on those retracted ids
   (reconcile.edges/retract-node-edges!); a clean changed-file scan also
   reconciles vanished qns and their attached Carto-slot edges.

   :retracted counts snippet rows, :edges-retracted counts edges, each summed
   over the deleted-file and changed-file paths."
  [{:keys [emit-fin reconcile-changed-files!]} {:keys [scope paths]}]
  (let [{:keys [project-id project-dir]} (carto-config/resolve-scan-scope scope)
        sp-sync       (scan/sync-source-paths! project-id project-dir)
        stale         (query/query-stale {:scope scope})
        universe      (reap-universe! project-id project-dir stale)
        stale-changed (->> (:stale-files stale)
                           (filter #(not= :deleted (:change %)))
                           (map :file)
                           vec)
        ;; An owned file whose form row a foreign reap kept (it shares the
        ;; nested copy's production id) is rescanned in this very sync, so
        ;; the row is re-indexed from, and re-tagged with, the file owning it.
        ;; A forced path OUTSIDE the scope root (a sibling worktree's copy of
        ;; the file, an old clone) is not this scope's file: rescanning it
        ;; here would stamp its hash row under this scope's key, the tracked
        ;; row leak. Dropped and reported.
        main-dir      (:main-dir (carto-config/worktree-of-path project-dir))
        out-of-root   (set (discovery/outside-root-paths
                            project-dir main-dir (remove str/blank? paths)))
        forced-paths  (->> (concat paths (:rescan universe))
                           (remove str/blank?)
                           (remove out-of-root)
                           (filter #(.exists (java.io.File. ^String %)))
                           vec)
        changed       (->> (concat stale-changed forced-paths)
                           distinct
                           vec)
        deleted-set   (->> (:stale-files stale)
                           (filter #(= :deleted (:change %)))
                           (map :file)
                           set)
        desc          (baseline/classify (assoc stale :scope scope))
        escalation    (full-scan-escalation sp-sync stale)]
    (cond
      ;; Coverage widened / dump was stale: incremental hashes can't see the
      ;; newly-covered files — escalate to a full scan.
      escalation
      (let [result (scan/scan-project! {:scope scope})
            reason (name escalation)]
        {:route     :full-scan
         :reason    reason
         :snippets  (or (:snippets result) 0)
         :edges     (or (:edges result) 0)
         :files     (or (:files result) 0)
         :universe  universe
         :message   (str "Source coverage changed (" reason
                         ") — ran full scan: " (or (:files result) 0) " files, "
                         (or (:snippets result) 0) " snippets")})

      ;; Cold baseline: nothing is tracked, so no-changes is unknowable and
      ;; incremental detection can never widen the baseline on its own.
      (and (baseline/cold? desc) (empty? forced-paths))
      (let [result (scan/scan-project! {:scope scope})]
        {:route     :full-scan
         :reason    "cold-baseline"
         :strategy  :cold
         :baseline  (:baseline desc)
         :snippets  (or (:snippets result) 0)
         :edges     (or (:edges result) 0)
         :files     (or (:files result) 0)
         :universe  universe
         :message   (str "Cold hash baseline (0 tracked files) — deletions and "
                         "additions are undetectable; ran full scan: "
                         (or (:files result) 0) " files, "
                         (or (:snippets result) 0) " snippets")})

      (and (empty? changed) (empty? deleted-set))
      {:route    :no-changes
       :changed  0
       :strategy (:strategy desc)
       :baseline (:baseline desc)
       :universe universe
       :message  "Everything up to date — no changes detected"}

      :else
      (let [;; Hash BEFORE parsing. A hash taken after the rescan could describe
            ;; an edit that landed between parse and hash, certifying bytes the
            ;; index never saw as fresh. A pre-parse hash errs the safe way: if
            ;; the file changed meanwhile, its stored hash differs from disk and
            ;; the next sync rescans it.
            pre-hashes  (into {}
                              (keep (fn [f]
                                      (when-let [h (scan/file-content-hash f)]
                                        [f h])))
                              changed)
            result      (when (seq changed)
                          (let [res (scan/scan-files! {:scope scope :files changed :force? true})]
                            ;; A file the rescan certified no longer owes the
                            ;; re-projection a form verb's write left owed.
                            (owed/clear! (vec (:certified-files res)))
                            res))
            old-hashes  (:stored-hashes stale)
            ;; A hash row certifies that the index matches the file, so only a
            ;; file the rescan proved indexed earns a new one. The rest keep
            ;; their previous row, so disk still differs from it and the next
            ;; sync sees them as changed rather than silently up to date.
            certified   (set (:certified-files result))
            new-hashes  (select-keys pre-hashes (filter certified changed))
            uncertified (- (count changed) (count new-hashes))
            merged      (-> (merge old-hashes new-hashes)
                            (as-> m (reduce dissoc m deleted-set)))
            hash-summary (scan/store-hashes! merged project-id)
            ;; Reaped set = query-stale's :deleted classification UNION the
            ;; paths the hash pass itself proved missing on disk.
            gone-files  (into deleted-set (:deleted-paths hash-summary))
            deleted-reconcile
            (when (seq gone-files)
              (reconcile/sweep-deleted-files! project-id (vec gone-files)))
            ;; The vanished rows are gone; the edges incident on them are not —
            ;; chain the edge retraction off the ids the sweep just retracted.
            deleted-ids (seq (:retracted-ids deleted-reconcile))
            deleted-edges
            (when deleted-ids
              (reconcile-edges/retract-node-edges! project-id (vec deleted-ids)))
            changed-reconcile
            (when (seq changed)
              (reconcile-changed-files! project-id changed result))
            retracted   (+ (or (:retracted deleted-reconcile) 0)
                           (or (:retracted changed-reconcile) 0))
            edges-retracted (+ (or (:edges-retracted changed-reconcile) 0)
                               (or (:retracted deleted-edges) 0))
            _           (emit-fin project-id {:status :done :result result :error nil})
            forced?     (boolean (seq forced-paths))
            snippets    (or (:snippets result) 0)]
        {:route        :incremental
         :synced-files (count changed)
         :files        (count changed)
         :uncertified  uncertified
         :deleted      (count gone-files)
         :retracted    retracted
         :edges-retracted edges-retracted
         :snippets     snippets
         ;; Per-kind form counts: :inserted / :updated are the rescan's landed
         ;; snippet upserts (new row vs replaced row), :retracted the stale
         ;; snippet rows removed above. :snippets stays for back-compat.
         :inserted     (long (or (:inserted result) 0))
         :updated      (long (or (:updated result) 0))
         :forced-paths (count forced-paths)
         :timings      (:timings result)
         :lsp-deferred (:lsp-deferred result)
         :universe     universe
         :message      (str "Synced " (count changed) " changed files"
                            (when forced?
                              (str " (" (count forced-paths)
                                   " forced via :paths)"))
                            ", updated " snippets " snippets"
                            (when (pos? (count gone-files))
                              (str ", removed " (count gone-files)
                                   " deleted files ("
                                   (or retracted 0)
                                   " stale snippets retracted)")))}))))

(defn- run-sync-uncoalesced
  "sync-scope!* unless deps carry a :sync! to stand in for it. The default
   branch names sync-scope!* literally so the param audit can follow it."
  [deps params]
  (if-let [sync! (:sync! deps)]
    (sync! deps params)
    (sync-scope!* deps params)))

(def ^:private sync-wait-ms
  "How long a synchronous sync waits for another sync of the same scope."
  60000)

(defn- run-sync
  "Run a sync of `params`' scope, at most one per scope at a time.

   Syncs of one scope are serialized, and a plain sync that arrives while one
   is running is answered by the next sync that STARTS after it arrived (see
   `cartography.coalesce`), so a burst of agents syncing one scope costs at
   most two syncs instead of one each. A sync naming :paths is serialized but
   never coalesced: those files must be rescanned whatever a plain sync found.

   `wait-ms` bounds the wait for a running sync; past it the call throws
   :carto/busy."
  ([deps params] (run-sync deps params sync-wait-ms))
  ([deps {:keys [scope paths] :as params} wait-ms]
   (let [{:keys [project-id]} (carto-config/resolve-scan-scope scope)]
     (:result
      (coalesce/run-coalesced! [::sync project-id]
                               {:wait-ms wait-ms :reuse? (empty? paths)}
                               #(run-sync-uncoalesced deps params))))))

(defn dispatch-sync-async!*
  "Fire-and-forget sync: stamp :running for the scope, run the sync on the
   submitted thread, then finalize with its result or error so `status`
   reports the outcome. Answers at once with the wire map.

   deps: sync-scope!* deps plus
     :seed-running!    (pid -> any)
     :finalize-scope!  (pid {:result r} | {:error msg} -> any)
     :scan-in-flight?  (pid -> boolean)
     :submit!          (thunk -> any), default future-call
     :sync!            (deps params -> route map), default sync-scope!*

   A scope already in flight is answered with :status \"running\" and nothing
   is dispatched. The scan-finished emit is finalize-scope!'s alone, so the
   sync's own :emit-fin is silenced on this path."
  [{:keys [seed-running! finalize-scope! scan-in-flight? submit!] :as deps}
   {:keys [scope] :as params}]
  (let [{:keys [project-id]} (carto-config/resolve-scan-scope scope)]
    (if (scan-in-flight? project-id)
      {:command "sync"
       :status  "running"
       :scope   project-id
       :message (str "A scan or sync is already in flight for " project-id
                     ". Use command='status' to check progress.")}
      (let [submit! (or submit! future-call)
            deps'   (assoc deps :emit-fin (fn [_ _] nil))]
        (seed-running! project-id)
        (submit!
         (fn []
           (try
             (finalize-scope! project-id {:result (run-sync deps' params 600000)})
             (catch Throwable e
               (finalize-scope! project-id {:error (or (ex-message e)
                                                       (str (class e)))})))))
        {:command "sync"
         :status  "started"
         :async   true
         :scope   project-id
         :message (str "Sync dispatched for " project-id
                       ". Use command='status' to check progress.")}))))

(defn- background?
  "True when the caller asked for the dispatched path. `background` is the
   advertised spelling; `async?` is kept as an alias. A bare `async` never
   reaches carto (the host dispatcher consumes it as its queue flag), but is
   honoured if it does."
  [params]
  (boolean (or (:background params) (:async? params) (:async params))))

(declare handle-sync-now*)

(defn handle-sync*
  "MCP shell over sync-scope!*: run the incremental sync flow and shape the
   result-map for the tool wire. deps as sync-scope!*, plus the
   dispatch-sync-async!* deps when :async is passed.

   :background true dispatches the sync in the background and answers at
   once with :status \"started\"; poll command='status'.

   :no-changes carries :baseline (tracked file count) so a caller can tell an
   up-to-date scope from one whose baseline is too small to have looked.

   :incremental carries :uncertified — changed files the rescan did not prove
   indexed, whose previous hash row was therefore left standing. A non-zero
   count means the scope is still behind and the next sync will revisit it."
  [deps params]
  (if (background? params)
    (text-result (dispatch-sync-async!* deps params))
    (handle-sync-now* deps params)))

(defn universe-reaped?
  "True when a sync's universe hygiene (its :universe) is worth reporting:
   foreign rows retracted, owned files rescanned or deferred, a worktree
   scope git calls gone, deferred or renamed (reported, never purged by a
   sync), or a failure the caller must hear about. Pure."
  [{:keys [foreign-files deferred rescan retire-candidates retire-deferred
           retire-renamed error]}]
  (boolean (or (pos? (long (or foreign-files 0)))
               (pos? (long (or deferred 0)))
               (seq rescan)
               (seq retire-candidates)
               (seq retire-deferred)
               (seq retire-renamed)
               error)))

(defn handle-sync-now*
  "The synchronous half of handle-sync*: run the sync and shape its route
   map for the wire. deps as sync-scope!*, :sync! optional. A sync whose
   universe hygiene retracted or retired anything (or failed) carries its
   counts on the wire as :universe; a clean one stays silent about it."
  [deps params]
  (let [{:keys [route universe] :as r} (run-sync deps params)
        wire (case route
               :full-scan   {:command   "sync"
                             :escalated :full-scan
                             :reason    (:reason r)
                             :snippets  (:snippets r)
                             :edges     (:edges r)
                             :files     (:files r)
                             :message   (:message r)}
               :no-changes  {:command  "sync"
                             :message  (:message r)
                             :changed  0
                             :baseline (:baseline r)}
               :incremental (-> r
                                (select-keys [:synced-files :deleted :retracted
                                              :edges-retracted :snippets
                                              :inserted :updated
                                              :forced-paths :uncertified :message
                                              :timings :lsp-deferred])
                                (as-> m (into {} (remove (comp nil? val)) m))
                                (assoc :command "sync")))]
    (text-result
     (cond-> wire
       (universe-reaped? universe) (assoc :universe universe)))))

(defn worktree-reap*
  "Data core of `carto worktree-reap`: purge the worktree scopes of the main
   checkout `scope` resolves to that git says are gone, COPY FIRST, and only
   with `:i-mean-it true` (dry-run otherwise). `opts` is merged over the
   handlers' scan-state seam, so a test injects the registry, the archive and
   the purge. Each purged scope's rows, edges and scan-state are first
   written to `<carto data dir>/reaped/<scope-id>-<ms>.edn`, and the archive
   path is reported under `:archives`; a scope whose copy fails is not
   purged. A worktree scope is refused: only its main checkout knows its
   siblings."
  [opts {:keys [scope i-mean-it]}]
  (let [{:keys [project-id project-dir]} (carto-config/resolve-scan-scope scope)]
    (if (wt/worktree-scope-id? project-id)
      {:refused (str project-id " is a worktree scope; reap from its main checkout")}
      (wt-enter/reap-retired! (merge {:scan-states-fn remembered-scan-states
                                      :clear-state-fn sstate/clear-scan-state!}
                                     opts)
                              {:main-dir  project-dir
                               :parent-id project-id
                               :i-mean-it (true? i-mean-it)}))))
