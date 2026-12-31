;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.queries
  "Read-side carto handlers: status, ns, fn, impact, stale,
   carto-editing-status. No scan-state mutation — pure queries over the
   cartography map, the scan-state atom, and the degraded-mode flag."
  (:require [clojure.string :as str]
            [hive-carto.cartography.config :as carto-config]
            [hive-carto.cartography.handlers.backend-verify :as bv]
            [hive-carto.cartography.graph-freshness :as graph]
            [hive-carto.cartography.handlers.common
             :refer [text-result error-result try-resolve coerce-int]]
            [hive-carto.cartography.handlers.kg-queries :as kg-queries]
            [hive-carto.cartography.handlers.scan-state :as sstate]
            [hive-carto.cartography.handlers.status-view :as sv]
            [hive-carto.cartography.query :as query]
            [hive-carto.cartography.scan :as scan]
            [hive-carto.cartography.scan.progress-view :as progress-view]
            [hive-carto.cartography.api :as carto-api]
            [hive-carto.cartography.admission :as admission]
            [hive-carto.cartography.handlers.polyglot.background :as pg-bg]
            [hive-carto.carto-editing.queries :as cq]
            [hive-dsl.result :refer [rescue]]
            [hive-carto.cartography.handlers.edge-index :as edge-index]
            [hive-carto.cartography.handlers.answer-rows :as answer-rows]
            [hive-carto.cartography.scope-path :as scope-path]))

(defn- state->status-view
  "Render one project-id's state as a public status map (no :command).
   Delegates to the total status-view renderer, injecting live progress,
   derived view, and scan-state coherence warnings."
  [project-id state]
  (let [now      (System/currentTimeMillis)
        running? (= :running (:status state))
        prog     (when running? (scan/progress project-id))
        derived  (when prog
                   (progress-view/derive-progress-view {:progress prog :now-ms now}))
        view     (sv/render project-id state
                            {:now-ms           now
                             :progress         prog
                             :derived-progress derived})]
    (cond-> view
      (:coherence-warning state)
      (assoc :coherence-warning (:coherence-warning state)))))

(defn- fanned-out-view
  "Impure shell for the workspace fan-out status: gathers each child's
   scan-state + wall clock, then delegates the fold to
   status-view/render-fanned-out."
  [project-id state]
  (let [children    (vec (:children state))
        child-views (mapv (fn [pid]
                            (if-let [s (sstate/hydrate-state! pid)]
                              (state->status-view pid s)
                              {:scope pid :status "idle"}))
                          children)]
    (sv/render-fanned-out {:project-id   project-id
                           :children     children
                           :child-views  child-views
                           :scheduled-at (:scheduled-at state)
                           :now-ms       (System/currentTimeMillis)})))

(defn- status-extras
  "Collect lane and tier counts, any background polyglot leg, and graph debt or a stuck store."
  [scope project-id]
  (let [pg-leg     (or (pg-bg/status-of project-id) (pg-bg/status-of scope))
        tiers      (carto-api/tracked-by-tier project-id)
        graph-view (graph/scope-health [(or scope project-id)])]
    (cond-> {:lanes (admission/lanes-view) :tiers tiers}
      pg-leg (assoc :polyglot-leg pg-leg)
      (or (:stuck-since graph-view) (seq (:owed-files graph-view)))
      (assoc :graph-store (-> graph-view
                             (update :stuck-since graph/timestamp)
                             (update :last-write-at graph/timestamp))))))

(defn handle-status
  "Check async scan progress.

   For a single-scope state, merges the live `scan/progress` snapshot
   and the derived view (progress-pct / rate / ETA / message) into the
   response so callers see tick-level progress without polling blind.

   For a workspace scope in `:fanned-out` state, walks every child
   project-id and surfaces per-child status + an aggregate summary so a
   single `status` call answers \"what is each project doing\" instead of
   returning an opaque `\"fanned-out\"` placeholder.

   Reads the scope BUCKET (`sstate/hydrate-scope-bucket!`): an absolute-path
   scope finds the row a scan persisted under the canonical project-id.

   A queue past its claim deadline is timed out (`recover-stale-queue!`) and a
   claimed scan whose worker stopped reporting past its timeout is failed
   (`recover-dead-worker!`) before the row is rendered, so a wedged scan reads
   as the terminal state it already is instead of `running` forever.

   Every answer carries `:lanes` (`admission/lanes-view`): the index lane and
   every busy lane with its occupants, so a caller refused for capacity can
   see which calls hold it. A polyglot leg `auto` dispatched in the
   background is reported under `:polyglot-leg` (`polyglot.background`).

   `:tiers` ({:clojure N :polyglot N}, `api/tracked-by-tier`) reports how
   many files EACH tier has a baseline for, read from the stored hashes, not
   from scan-state, so it survives the restart scan-state does not. That is
   how the idle answer tells a never-indexed scope from one merely not
   scanned in THIS process (`status-view/idle-message`). nil for a tier
   means its read failed, not zero.

   Progress is in-memory only; absent on idle/done after JVM restart,
   which is fine because the terminal :result conveys completion."
  [{:keys [scope]}]
  (let [[bucket-pid hydrated] (sstate/hydrate-scope-bucket! scope)
        project-id (or bucket-pid (carto-config/resolve-scope-or-pwd scope))
        state      (or (when hydrated
                         (or (sstate/recover-stale-queue! project-id)
                             (sstate/recover-dead-worker! project-id)))
                       hydrated)
        {:keys [tiers] :as extras} (status-extras scope project-id)]
    (cond
      (nil? state)
      (text-result (merge {:command "status"
                           :scope   project-id
                           :status  "idle"
                           :message (sv/idle-message tiers)}
                          extras))

      (= :fanned-out (:status state))
      (text-result (merge (assoc (fanned-out-view project-id state) :command "status") extras))

      :else
      (text-result (merge (assoc (state->status-view project-id state) :command "status") extras)))))

(defn handle-ns
  "Query namespace API surface from the cartography map."
  [{:keys [namespace scope]}]
  (if (str/blank? namespace)
    (error-result "Provide 'namespace' — the namespace to query (e.g. hive-carto.cartography.scan)")
    (let [result (query/query-namespace namespace {:scope scope})]
      (text-result result))))

(defn reconcile-edge-counts
  "Pure. `result` (a `query/query-function` map) with its :callers / :callees
   counts reconciled against the call-edge rows `carto_callers` /
   `carto_callees` answer from (`caller-rows`, `callee-rows`, each a seq of
   {:qn ..}).

   `query-function` counts KG `traverse` neighbours; the edge verbs read the
   carto call-edge index. The two drifted (an earlier bug report:
   `fn` said 0 callers where `carto_callers` found 23), and a confident 0 from
   the cheap orientation verb reads as 'nothing depends on this'. So each
   count is the LARGER of the two sources, the source that won is named
   under :edge-source, and the edge-index qns are listed in the markdown when
   they are what the count rests on."
  [result caller-rows callee-rows]
  (let [qns        (fn [rows] (vec (sort (distinct (keep :qn rows)))))
        caller-qns (qns caller-rows)
        callee-qns (qns callee-rows)
        kg-callers (:callers result 0)
        kg-callees (:callees result 0)
        section    (fn [title xs]
                     (str "### " title " (" (count xs) ", call-edge index)\n"
                          (str/join "\n" (map #(str "- " %) xs))
                          "\n\n"))
        use-edges? (fn [kg xs] (> (count xs) kg))]
    (cond-> (assoc result
                   :callers     (max kg-callers (count caller-qns))
                   :callees     (max kg-callees (count callee-qns))
                   :edge-source {:callers (if (use-edges? kg-callers caller-qns) :call-edges :kg)
                                 :callees (if (use-edges? kg-callees callee-qns) :call-edges :kg)})
      (use-edges? kg-callers caller-qns)
      (update :markdown str (section "Callers" caller-qns))
      (use-edges? kg-callees callee-qns)
      (update :markdown str (section "Callees" callee-qns)))))

(defn handle-fn
  "Query function details + callers + callees from KG.

   Accepts `:qn` (canonical) or `:function` (legacy alias).

   Counts are reconciled (`reconcile-edge-counts`) with the call-edge index
   `carto_callers` / `carto_callees` read, so `fn` never reports 0 where
   those verbs find edges. Either edge read failing degrades to the KG
   count alone."
  [{:keys [qn function scope]}]
  (let [target (or qn function)]
    (if (str/blank? target)
      (error-result "Provide 'qn' — qualified name like ns/fn-name")
      (let [result  (query/query-function target {:scope scope})
            callers (rescue nil (cq/carto-callers {:qn target :scope scope}))
            callees (rescue nil (cq/carto-callees {:qn target :scope scope}))]
        (text-result (reconcile-edge-counts result callers callees))))))

(defn handle-impact
  "Impact analysis: what depends on target?

   Accepts `:qn` (canonical) or `:function` (legacy alias). An absolute-path
   scope (respelled canonically) walks only dependents under that tree
   (`kg-queries/scoped-rows`). `:paths` (e.g. [\"src\"], resolved relative to
   the scope root) keeps only dependents whose file lies under them, at every
   level of the walk, and the summary says so. A zero-dependent answer
   carries `kg-queries/zero-answer-verdict` under `:index`; any verdict other
   than a plain indexed one replaces the coverage claim in `:summary`."
  [{:keys [qn function namespace scope depth paths]}]
  (let [target (or qn function namespace)
        scope  (scope-path/canonical-scope scope)
        root   (kg-queries/answer-root scope)
        probe  (kg-queries/paths-filter paths root :file [])]
    (cond
      (str/blank? target)
      (error-result "Provide 'qn' or 'namespace' — the target to analyze")

      (:error probe)
      (error-result (:error probe))

      :else
      (let [narrow (fn [rows]
                     (:rows (kg-queries/paths-filter paths root :file
                                                     (kg-queries/scoped-rows rows scope))))
            result (query/query-impact target {:scope   scope
                                               :depth   (coerce-int depth)
                                               :rows-fn narrow})
            miss?  (not (contains? result :direct))
            v      (when (zero? (:dependents result 0))
                     (kg-queries/zero-answer-verdict
                      [] (rescue nil (edge-index/edge-index scope [])) miss?
                      #(kg-queries/scope-indexed? {:scope scope})))
            shown  (:paths-display probe)]
        (text-result
         (cond-> (assoc result :command "impact" :scope scope)
           (seq shown) (assoc :paths shown
                              :summary (str (:summary result) "; only dependents under "
                                            (str/join ", " shown)))
           (and v (or (false? (:indexed? v)) (:reason v)))
           (assoc :index v
                  :summary (answer-rows/answer-summary {:rows [] :paths shown}
                                                       "dependents" v))))))))

(defn handle-stale
  "Detect changed files vs stored content hashes, in BOTH tiers.

   Delegates to `api/stale` so this verb and the REPL facade cannot give one
   scope two different answers."
  [{:keys [scope]}]
  (let [result (carto-api/stale :scope scope)]
    (text-result (dissoc result :stored-hashes))))

(def ^:private recent-post-write-limit
  "How many settled post-write passes `carto-editing-status` reports."
  10)

(defn handle-carto-editing-status
  "Report carto-editing pipeline registration status, and under
   :post-write :recent the post-write passes that settled most recently
   (newest first), each with its commit-id, file, scope and outcome, the
   outcome carrying its index :evidence when the index leg reported one.
   With :commit-id, :post-write :commit answers that commit's settled
   outcome, from this process or from the store after a restart. A write
   answered :pending is read back here instead of re-indexed.

   :reprojection-owed lists the files a write-form, insert-form or
   delete-form left with a failed KG re-projection (oldest first): those
   writes keep no commit, so this is where their debt is read. reconcile or
   a carto sync of the file clears it.

   :reindex-pending lists the files whose post-write KG re-projection is
   running right now (newest first, with :ns, :scope and :age-ms): a plan
   verb that misses one of their forms in the KG reads the file from disk."
  [{:keys [commit-id]}]
  (let [events-fn       (try-resolve 'hive-carto.carto-editing.events/events-registered?)
        interceptors-fn (try-resolve 'hive-carto.artisan.carto.apply.interceptors/interceptors-applied?)
        snapshot-fn     (try-resolve 'hive-carto.carto-editing.errors/snapshot)
        settled-fn      (try-resolve 'hive-carto.carto-editing.post-write/recent-settled)
        owed-fn         (try-resolve 'hive-carto.carto-editing.reprojection-owed/owed)
        pending-fn      (try-resolve 'hive-carto.carto-editing.reindex-pending/snapshot)
        vector-fn       (try-resolve 'hive-carto.cartography.vector-health/probe)
        vector-health   (if vector-fn
                          (vector-fn)
                          {:error "hive-carto.cartography.vector-health not available"})
        ;; Only a MEASURED width disagreement fails the pipeline: a host with
        ;; no :carto store or no :embedding/dimension port is reported, not
        ;; failed.
        vector-ok?      (not= :carto/vector-dim-mismatch (:error vector-health))
        events          (if events-fn
                          (events-fn)
                          {:error "hive-carto.carto-editing.events not available"})
        interceptors    (if interceptors-fn
                          (interceptors-fn)
                          {:error "hive-carto.artisan.carto.apply.interceptors not available"})
        last-results    (if snapshot-fn
                          (into {}
                                (keep (fn [[stage entry]]
                                        (when-let [s (kg-queries/summarize-last-result entry)]
                                          [stage s])))
                                (snapshot-fn))
                          {})
        post-write      (if settled-fn
                          (cond-> {:recent (vec (take recent-post-write-limit (settled-fn)))}
                            (not (str/blank? (str commit-id)))
                            (assoc :commit (let [rows (settled-fn (str commit-id))]
                                             (or (first rows)
                                                 {:commit-id (str commit-id)
                                                  :settled? false
                                                  :note "no settled pass recorded for this commit yet"}))))
                          {:error "hive-carto.carto-editing.post-write not available"})
        all-bools?      (fn [m]
                          (and (map? m)
                               (not (:error m))
                               (every? true? (vals m))))
        all-ok?         (and (all-bools? events) (all-bools? interceptors))
        degraded        (bv/degraded?)]
    (text-result (cond-> {:command           "carto-editing-status"
                          :events            events
                          :interceptors      interceptors
                          :last-results      last-results
                          :post-write        post-write
                          :reprojection-owed (if owed-fn (owed-fn) [])
                          :reindex-pending   (if pending-fn (pending-fn) [])
                          :vector-health     vector-health
                          :all-ok?           (and all-ok? vector-ok? (nil? degraded))}
                   degraded (assoc :degraded degraded)))))
