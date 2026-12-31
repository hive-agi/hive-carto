;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.apply.propagation.store
  "Vectordb / KG-edge write helpers for carto-editing propagation.

   These bridge fns are *not* stubbed individually by the golden tests
   (which stub `query-carto-entries`, `get-entry-by-id`, `find-callers-via-kg`,
   `find-callers-via-lsp` and `inject-piggyback-warning!` directly on
   `hive-carto.artisan.carto.apply.propagation`). Splitting them out keeps
   the propagation namespace focused on event handlers."
  (:require [hive-carto.artisan.carto.apply.propagation.common :as common]
            [hive-spi.log.ports :as log]
            [hive-carto.cartography.identity :as cid]
            [hive-carto.cartography.scan.edge :as scan-edge]
            [hive-carto.cartography.slots :as slots]
            [clojure.string :as str]
            [malli.core :as m]))

(declare add-carto-edge!)

(defn add-memory-entry-with-supersede!
  "Upsert the carto snippet for `qn` at its canonical (qn, project-id) id, and
   add a :supersedes edge to `old-entry-id` when that names a different row.
   The edge goes to the :carto SLOT via add-carto-edge! (the store carto
   reads query). Callers that pass no `:qn` get a store-minted id."
  [{:keys [qn content tags project-id old-entry-id]}]
  (when-let [index-fn (common/resolve-fn 'hive-carto.cartography.vectordb-facade/index-memory-entry!)]
    (try
      (let [hash-fn    (common/resolve-fn 'hive-carto.cartography.vectordb-facade/content-hash)
            c-hash     (when hash-fn (hash-fn content))
            scoped-tags (common/inject-scope-tags tags project-id)
            canonical  (when qn (cid/canonical-id qn project-id))
            new-id     (index-fn (cond-> {:type       "snippet"
                                          :content    content
                                          :tags       scoped-tags
                                          :duration   "long"
                                          :project-id project-id}
                                   canonical (assoc :id canonical)
                                   c-hash (assoc :content-hash c-hash)))]
        (when (and new-id old-entry-id (not= (str new-id) (str old-entry-id)))
          (try
            (add-carto-edge! {:from       (str new-id)
                              :to         (str old-entry-id)
                              :relation   :supersedes
                              :scope      project-id
                              :confidence 1.0})
            (catch Exception e
              (log/debug "Supersede edge creation failed:" (ex-message e)))))
        new-id)
      (catch Exception e
        (log/error "Carto re-scan memory entry failed:" (ex-message e))
        nil))))

(defn update-row-line!
  "Rewrite the `line:` tag of carto row `id` (current `tags`) to `line`,
   leaving content, id and embedding alone: a metadata write when the :carto
   store offers one, else the re-embedding update. Returns the facade's
   {:mode :metadata|:reembed} map, or nil when the facade is unavailable or
   the write failed."
  [{:keys [id tags line]}]
  (when-let [update-fn (common/resolve-fn 'hive-carto.cartography.vectordb-facade/update-metadata!)]
    (try
      (update-fn id {:tags (-> (remove #(str/starts-with? (str %) "line:") tags)
                               vec
                               (conj (str "line:" line)))})
      (catch Exception e
        (log/debug "Carto line reconcile: update failed for" id (ex-message e))
        nil))))

(defn remove-carto-edges-for-node!
  "Retract all `relation` edges from/to `node-id` in the :carto SLOT (the
   store carto reads actually query). Returns count removed; 0 when the
   slot bridge is unavailable."
  [node-id relation direction]
  (let [qfn (slots/slot-fn :query)
        tx! (slots/slot-fn :transact!)
        q   (if (= direction :outgoing)
              '[:find ?e :in $ ?n ?rel
                :where [?e :kg-edge/from ?n] [?e :kg-edge/relation ?rel]]
              '[:find ?e :in $ ?n ?rel
                :where [?e :kg-edge/to ?n] [?e :kg-edge/relation ?rel]])]
    (if (and qfn tx!)
      (let [eids (try (mapv first (qfn :carto q [node-id relation]))
                      (catch Exception _ []))]
        (when (seq eids)
          (try (tx! :carto (mapv (fn [eid] [:db/retractEntity eid]) eids))
               (catch Exception _ nil)))
        (count eids))
      0)))

(defn add-carto-edge!
  "Assert one edge into the :carto SLOT in scan-canonical entity format
   (scan.edge/->kg-edge-tx): :kg-edge/id is deterministic on
   (from,to,relation,scope,source-type), so a later full scan upserts the
   same entity instead of duplicating it. Dedup-guarded: no-op when an
   identical (from,to,relation,scope) edge already exists (the 845k-dup
   lesson, kanban 20260521200036). Returns :added, :exists, or nil when the
   slot bridge is unavailable."
  [{:keys [from to relation scope] :as em}]
  (let [qfn (slots/slot-fn :query)
        tx! (slots/slot-fn :transact!)]
    (when (and qfn tx!)
      (let [existing (try (qfn :carto
                               '[:find ?e :in $ ?f ?t ?rel ?scope
                                 :where [?e :kg-edge/from ?f] [?e :kg-edge/to ?t]
                                        [?e :kg-edge/relation ?rel]
                                        [?e :kg-edge/scope ?scope]]
                               [from to relation scope])
                          (catch Exception _ nil))]
        (if (seq existing)
          :exists
          (do (tx! :carto [(scan-edge/->kg-edge-tx
                            (java.util.Date.) scope
                            (select-keys em [:from :to :relation :confidence :source-type]))])
              :added))))))

(defn- stale-edge-retractions
  "Find outgoing edges in the requested relations that the replacement does not retain."
  [node-id relations fresh-ids]
  (for [rel relations
        [eid id] (slots/query :carto
                             '[:find ?e ?id :in $ ?n ?rel
                               :where [?e :kg-edge/from ?n]
                                      [?e :kg-edge/relation ?rel]
                                      [?e :kg-edge/id ?id]]
                             [node-id rel])
        :when (not (contains? fresh-ids id))]
    [:db/retractEntity eid]))

(defn add-carto-edges!
  "Batch assertion with dedup, or atomic outgoing replacement for one node.
   In replacement mode the specified relation sets are retracted and their
   new edges asserted in the same transaction, even for an empty new set."
  ([edge-maps]
   (let [qfn (slots/slot-fn :query)
         tx! (slots/slot-fn :transact!)
         ems (vec (distinct edge-maps))]
     (when (and qfn tx! (seq ems))
       (let [present (try (set (qfn :carto
                                    '[:find ?f ?t ?rel ?scope :in $ [?f ...]
                                      :where [?e :kg-edge/from ?f] [?e :kg-edge/to ?t]
                                             [?e :kg-edge/relation ?rel] [?e :kg-edge/scope ?scope]]
                                    [(vec (distinct (map :from ems)))]))
                          (catch Exception _ #{}))
             fresh (remove #(contains? present ((juxt :from :to :relation :scope) %)) ems)
             now (java.util.Date.)]
         (when (seq fresh)
           (tx! :carto (mapv #(scan-edge/->kg-edge-tx now (:scope %) %) fresh)))
         {:added (count fresh) :exists (- (count ems) (count fresh))}))))
  ([edge-maps node-id relations]
   (when (and (slots/available? :query) (slots/available? :transact!))
     (let [now (java.util.Date.)
           fresh (mapv #(scan-edge/->kg-edge-tx now (:scope %) %) (distinct edge-maps))
           fresh-ids (set (map :kg-edge/id fresh))
           stale (stale-edge-retractions node-id relations fresh-ids)
           tx (into (vec stale) fresh)]
       (when (seq tx) (slots/transact! :carto tx))
       {:added (count fresh) :exists 0}))))

(defn remove-all-edges-for-node!
  "Remove every incoming and outgoing edge for `node-id`: retracts from the
   :carto SLOT (the store carto reads query) and best-effort sweeps the
   legacy default KG store for pre-slot-migration rows. Returns the number
   of distinct edge entities submitted for removal across both stores."
  [node-id]
  (let [slot-removed
        (let [qfn (slots/slot-fn :query)
              tx! (slots/slot-fn :transact!)]
          (if (and qfn tx!)
            (let [eids (try
                         (into []
                               (comp cat (map first))
                               [(qfn :carto '[:find ?e :in $ ?n
                                              :where [?e :kg-edge/from ?n]] [node-id])
                                (qfn :carto '[:find ?e :in $ ?n
                                              :where [?e :kg-edge/to ?n]] [node-id])])
                         (catch Exception e
                           (log/debug "Carto deleted-snippet slot-edge lookup failed:"
                                      node-id (ex-message e))
                           []))
                  eids (vec (distinct eids))]
              (when (seq eids)
                (try (tx! :carto (mapv (fn [eid] [:db/retractEntity eid]) eids))
                     (catch Exception e
                       (log/debug "Carto deleted-snippet slot-edge cleanup failed:"
                                  node-id (ex-message e)))))
              (count eids))
            0))
        get-from (common/resolve-fn 'hive-mcp.knowledge-graph.edges/get-edges-from)
        get-to   (common/resolve-fn 'hive-mcp.knowledge-graph.edges/get-edges-to)
        remove!  (common/resolve-fn 'hive-mcp.knowledge-graph.edges/remove-edge!)
        outgoing (if get-from
                   (try
                     (or (get-from node-id) [])
                     (catch Exception e
                       (log/debug "Carto deleted-snippet outgoing-edge lookup failed:"
                                  node-id (ex-message e))
                       []))
                   [])
        incoming (if get-to
                   (try
                     (or (get-to node-id) [])
                     (catch Exception e
                       (log/debug "Carto deleted-snippet incoming-edge lookup failed:"
                                  node-id (ex-message e))
                       []))
                   [])
        edge-ids (->> (concat outgoing incoming)
                      (keep :kg-edge/id)
                      distinct
                      vec)]
    (if remove!
      (do
        (doseq [edge-id edge-ids]
          (try
            (remove! edge-id)
            (catch Exception e
              (log/debug "Carto deleted-snippet edge cleanup failed:" edge-id
                         (ex-message e)))))
        (+ slot-removed (count edge-ids)))
      slot-removed)))

(defn purge-entry!
  "Remove a deleted carto snippet's KG edges and vector entry.
   Best-effort: missing bridges or an individual backend failure never throw."
  [entry-id]
  (let [edges-removed (remove-all-edges-for-node! entry-id)
        delete-entry! (common/resolve-fn
                       'hive-carto.cartography.vectordb-facade/delete-entry!)]
    (if delete-entry!
      (try
        (delete-entry! entry-id)
        {:id entry-id :edges-removed edges-removed :deleted? true}
        (catch Exception e
          (log/debug "Carto deleted-snippet vector cleanup failed:" entry-id
                     (ex-message e))
          {:id entry-id :edges-removed edges-removed :deleted? false}))
      {:id entry-id :edges-removed edges-removed :deleted? false})))

(def EdgeMap
  "One carto edge to assert."
  [:map
   [:from :string] [:to :string] [:relation :keyword] [:scope :any]
   [:confidence {:optional true} [:maybe number?]]
   [:source-type {:optional true} :any]])

(m/=> add-memory-entry-with-supersede!
      [:=> [:cat [:map
                  [:qn {:optional true} [:maybe :string]]
                  [:content {:optional true} [:maybe :string]]
                  [:tags {:optional true} [:maybe [:sequential :any]]]
                  [:project-id {:optional true} :any]
                  [:old-entry-id {:optional true} :any]]]
       :any])

(m/=> update-row-line! [:=> [:cat [:map [:id :any] [:tags [:maybe [:sequential :any]]] [:line :any]]]
                        [:maybe [:map [:mode {:optional true} [:enum :metadata :reembed]]]]])

(m/=> remove-carto-edges-for-node! [:=> [:cat :any :keyword [:enum :outgoing :incoming]] [:int {:min 0}]])

(m/=> add-carto-edge! [:=> [:cat EdgeMap] [:maybe [:enum :added :exists]]])

(m/=> add-carto-edges!
      [:function
       [:=> [:cat [:sequential EdgeMap]] [:maybe [:map [:added :int] [:exists :int]]]]
       [:=> [:cat [:sequential EdgeMap] :any [:sequential :keyword]]
        [:maybe [:map [:added :int] [:exists :int]]]]])

(m/=> remove-all-edges-for-node! [:=> [:cat :any] [:int {:min 0}]])

(m/=> purge-entry! [:=> [:cat :any] [:map [:id :any] [:edges-removed [:int {:min 0}]] [:deleted? :boolean]]])