;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.repository.registry
  "Portable-core query specs + row/tx shaping for the carto Repository.

   `build-spec` is the defmulti that emits {:datalog :inputs :limit} for each
   portable query-id. Templates use ONLY portable-core builtins (= < > count
   pull get-else missing? ground + arith/string/coll) — never :fulltext.

   Row helpers (edge-rows, hydrate-neighbors, bounded-bfs, *->tx) and the
   tested composite-score live here too, since they are the value-shaping
   contract the SlotRepository protocol impls compose."
  (:require [hive-dsl.result :as r]
            [hive-carto.cartography.locator :as loc]
            [hive-carto.cartography.slots :as slots]))

;; =============================================================================
;; Pull patterns
;; =============================================================================

(def default-limit 1000)

;; =============================================================================
;; build-spec — portable-core datalog templates
;; =============================================================================

(defmulti build-spec
  "Emit {:datalog :inputs :limit} for a portable query-id. Inputs follow the
   template :in order (after the implicit $)."
  (fn [id _params] id))

(defmethod build-spec :callers
  [_ {:keys [node rel scopes limit]}]
  {:datalog '[:find (pull ?e [:kg-edge/from :kg-edge/to :kg-edge/relation :kg-edge/confidence :kg-edge/id
                              :kg-edge/file :kg-edge/line :kg-edge/col])
              :in $ [?n ...] ?rel [?scope ...]
              :where [?e :kg-edge/to ?n] [?e :kg-edge/relation ?rel] [?e :kg-edge/scope ?scope]]
   :inputs [(vec (if (coll? node) node [node])) rel (vec scopes)]
   :limit (or limit default-limit)})

(defmethod build-spec :callees
  [_ {:keys [node rel scopes limit]}]
  {:datalog '[:find (pull ?e [:kg-edge/from :kg-edge/to :kg-edge/relation :kg-edge/confidence :kg-edge/id
                              :kg-edge/file :kg-edge/line :kg-edge/col])
              :in $ [?n ...] ?rel [?scope ...]
              :where [?e :kg-edge/from ?n] [?e :kg-edge/relation ?rel] [?e :kg-edge/scope ?scope]]
   :inputs [(vec (if (coll? node) node [node])) rel (vec scopes)]
   :limit (or limit default-limit)})

;; :caller-count is a pull (not scalar agg): Datalevin returns () for a `.`
;; aggregate combined with a [?scope ...] collection binding. Callers count
;; the returned rows.
(defmethod build-spec :caller-count
  [_ {:keys [node scopes limit]}]
  (build-spec :callers {:node node :rel :depends-on :scopes scopes :limit limit}))

(defmethod build-spec :callers-frontier
  [_ {:keys [nodes scopes limit]}]
  (build-spec :callers {:node (vec nodes) :rel :depends-on :scopes scopes :limit limit}))

(defmethod build-spec :edge-by-relation
  [_ {:keys [rel scopes limit]}]
  {:datalog '[:find (pull ?e [:kg-edge/from :kg-edge/to :kg-edge/relation :kg-edge/confidence :kg-edge/id
                              :kg-edge/file :kg-edge/line :kg-edge/col])
              :in $ ?rel [?scope ...]
              :where [?e :kg-edge/relation ?rel] [?e :kg-edge/scope ?scope]]
   :inputs [rel (vec scopes)]
   :limit (or limit default-limit)})

(defmethod build-spec :grounding
  [_ {:keys [path scope]}]
  {:datalog '[:find ?vc ?ca ?cb ?rc ?ch ?gc
              :in $ ?path ?scope
              :where [?d :disc/path ?path] [?d :disc/project-id ?scope]
                     [?d :disc/volatility-class ?vc] [?d :disc/certainty-alpha ?ca]
                     [?d :disc/certainty-beta ?cb]
                     [(get-else $ ?d :disc/read-count 0) ?rc]
                     [(get-else $ ?d :disc/content-hash "") ?ch]
                     [(get-else $ ?d :disc/git-commit "") ?gc]]
   :inputs [path scope]
   :limit 1})

(defmethod build-spec :grounding-batch
  [_ {:keys [paths scope]}]
  {:datalog '[:find ?path ?vc ?ca ?cb
              :in $ [?path ...] ?scope
              :where [?d :disc/path ?path] [?d :disc/project-id ?scope]
                     [?d :disc/volatility-class ?vc] [?d :disc/certainty-alpha ?ca]
                     [?d :disc/certainty-beta ?cb]]
   :inputs [(vec paths) scope]
   :limit default-limit})

(defmethod build-spec :centrality
  [_ {:keys [node metric]}]
  {:datalog '[:find ?v . :in $ ?node ?attr
              :where [?s :synth/node-id ?node] [?s ?attr ?v]]
   :inputs [node (or metric :synth/betweenness)]
   :limit 1})

(defmethod build-spec :community
  [_ {:keys [node]}]
  {:datalog '[:find ?c . :in $ ?node
              :where [?s :synth/node-id ?node] [?s :synth/community-id ?c]]
   :inputs [node]
   :limit 1})

;; =============================================================================
;; Find/row normalization
;; =============================================================================

(defn normalize-find
  "Coerce a raw datalog find result into a vector of rows (sets/seqs -> vec)."
  [results]
  (cond
    (nil? results) []
    (coll? results) (vec results)
    :else [results]))

(defn edge-rows
  "Project pull-find results ([[{edge}] ...] or [{edge} ...]) into edge maps,
   dropping self-loops (from = to)."
  [results]
  (->> (normalize-find results)
       (map (fn [row] (if (and (sequential? row) (map? (first row))) (first row) row)))
       (filter map?)
       (remove (fn [e] (= (:kg-edge/from e) (:kg-edge/to e))))
       vec))

(defn portable-only
  "Pass-through guard for raw datalog specs (no fulltext allowed — the gate
   already rejects non-allowlisted call syms, so this just ensures map shape)."
  [spec]
  (cond
    (map? spec) spec
    :else {:datalog spec :limit default-limit}))

;; =============================================================================
;; PHASE-2 neighbor hydration via ILocator (best-effort; degrade on miss)
;; =============================================================================

(defn hydrate-neighbors
  "Attach :file/:line/:qn to each edge row by hopping the neighbor node id
   (:from for callers, :to for callees) through the ILocator. Best-effort:
   locator misses leave the row with only its edge fields. `direction` is
   :from (callers) or :to (callees)."
  [locator rows direction scope]
  (let [nbr-key (if (= direction :from) :kg-edge/from :kg-edge/to)]
    (r/ok
     (mapv
      (fn [e]
        (let [nid (get e nbr-key)
              hit (when (and locator nid)
                    (let [res (loc/resolve-form-location locator nid scope)]
                      (when (r/ok? res) (:ok res))))
              base (cond-> {:node nid
                            :relation (:kg-edge/relation e)
                            :confidence (:kg-edge/confidence e)
                            :edge-id (:kg-edge/id e)}
                     hit (assoc :file (:file hit) :line (:line hit)
                                :qn (:entry-id hit)))
              occurrence? (or (some? (:kg-edge/file e))
                              (some? (:kg-edge/line e))
                              (some? (:kg-edge/col e)))]
          (cond-> base
            occurrence? (assoc :definition-file (:file base)
                               :definition-line (:line base))
            (some? (:kg-edge/file e)) (assoc :file (:kg-edge/file e))
            (some? (:kg-edge/line e)) (assoc :line (:kg-edge/line e))
            (some? (:kg-edge/col e)) (assoc :col (:kg-edge/col e)))))
      rows))))

;; =============================================================================
;; Bounded BFS (impact)
;; =============================================================================

(def ^:private bfs-frontier-cap 256)
(def ^:private bfs-total-cap 2000)

(defn bounded-bfs
  "Breadth-first impact traversal. `frontier-fn` takes a seq of node ids and
   returns a Result of a run-spec result map ({:results ...}). Caps frontier
   width and total visited; sets :truncated? when a cap clips the walk.
   Returns a Result of {:reached [ids] :depth :truncated?}."
  [frontier-fn root depth]
  (loop [frontier #{root}
         visited #{root}
         d 0
         truncated? false]
    (if (or (>= d depth) (empty? frontier) (>= (count visited) bfs-total-cap))
      (r/ok {:reached (vec (disj visited root))
             :depth d
             :truncated? (or truncated? (>= (count visited) bfs-total-cap))})
      (let [res (frontier-fn (vec frontier))]
        (if (r/err? res)
          res
          (let [rows (edge-rows (get-in res [:ok :results]))
                nexts (into #{} (comp (map :kg-edge/from) (remove visited)) rows)
                clipped? (> (count nexts) bfs-frontier-cap)
                nexts (if clipped? (set (take bfs-frontier-cap nexts)) nexts)]
            (recur nexts (into visited nexts) (inc d) (or truncated? clipped?))))))))

;; =============================================================================
;; Tx shaping (writes)
;; =============================================================================

(defn build-retract
  "Retract-entity tx for an edge by its :kg-edge/id."
  [edge-id]
  [[:db/retractEntity [:kg-edge/id edge-id]]])

(defn edge->tx
  "Datascript/Datalevin tx-data for asserting one edge row in `scope`."
  [edge scope]
  [(merge {:kg-edge/scope scope} edge)])

(defn rows->tx
  "Flatten a seq of edge rows into tx-data scoped to `scope`."
  [rows scope]
  (mapv #(merge {:kg-edge/scope scope} %) rows))

(defn tx-result
  "Run `tx-data` against `slot` via the kg slots transactor, returning the
   tx-report. Effectful — callers wrap in r/try-effect*.

   Throws when no store provides :transact!, deliberately: this is the write
   path of the repository, and a silent nil would report a persisted row that
   never landed."
  [tx-data slot]
  (if-let [tx! (slots/slot-fn :transact!)]
    (tx! slot tx-data)
    (throw (ex-info "carto repository: no KG slot store provides :transact!"
                    {:slot slot :capability :transact!}))))

;; =============================================================================
;; Definition row + composite score
;; =============================================================================

(defn definition-row
  "Assemble the canonical definition row from located form + caller-count +
   grounding. `form` is the form-content Result-or-nil (degraded shape now)."
  [qn loc form caller-count grounding]
  {:qn qn
   :file (:file loc)
   :line (:line loc)
   :entry-id (:entry-id loc)
   :caller-count caller-count
   :content form
   :grounding grounding})

(def composite-score-weights
  "Explicit, summing-to-1.0 weights for composite-score."
  {:centrality 0.5 :confidence 0.3 :grounding 0.2})

(defn composite-score
  "Weighted composite of centrality, confidence, grounding (each 0..1).
   Pure; unit-tested. Missing components default to 0.0."
  ([components] (composite-score components composite-score-weights))
  ([components weights]
   (let [g (fn [k] (double (or (get components k) 0.0)))
         w (fn [k] (double (or (get weights k) 0.0)))]
     (+ (* (g :centrality) (w :centrality))
        (* (g :confidence) (w :confidence))
        (* (g :grounding)  (w :grounding))))))
