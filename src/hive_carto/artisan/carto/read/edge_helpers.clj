;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.read.edge-helpers
  "Edge-row + KG-slot helpers shared across carto read tools.

   Pure helpers over the KG snippet/edge model — no IO except slot/edge
   batch fetches. Belongs to the `read/` stratum."
  (:require [hive-carto.artisan.carto.read.resolve :as resolve]
            [hive-carto.carto-editing.config :as cfg]
            [hive-weave.parallel :as wp]
            [hive-dsl.result :as r :refer [rescue]]
            [hive-carto.carto-editing.dedup :as dedup]
            [hive-carto.cartography.slots :as slots]
            [malli.core :as m]))

(defn carto-slot-query
  "Run datalog `q` with `inputs` against the :carto KG slot.
   nil when no store is installed; store failures are swallowed."
  [q inputs]
  (rescue nil (slots/query :carto q inputs)))

(defn scope-has-edges?
  "True when the :carto slot holds at least one edge tagged with `scope`,
   false when it holds none, nil when the probe could not run.

   Settles what a zero-edge answer cannot: was the graph BLIND for this scope,
   or does the form genuinely have no callers. `scope` is canonicalized to its
   alias-set bucket exactly as `carto-edges-grouped` does, so a path-form scope
   matches edges tagged with the bare project-id and vice-versa — without that
   the probe reports 'no edges' for a fully indexed scope, which is the same
   silent zero it exists to catch.

   Projects distinct RELATIONS rather than edge ids, so the result set stays
   ~3 rows on the largest scope.

   Queries the store DIRECTLY rather than through `carto-slot-query`, which
   rescues to nil: a store that is present and failing would otherwise be
   indistinguishable from one holding no edges, and this probe would report
   'scope never indexed, run a scan' for a scope that is fully indexed behind
   a broken store. nil (not false) for both no store and a failing one.

   Distinct from the snippet-index probe: a scope can hold every indexed form
   and no edges at all, and then every caller query answers 0 while the form
   index looks healthy."
  [scope]
  (when (slots/available? :query)
    (rescue nil
      (let [scopes (:scopes (resolve/resolve-scope scope))
            rels   (if (seq scopes)
                     (slots/query :carto
                                  '[:find [?rel ...]
                                    :in $ [?scope ...]
                                    :where
                                    [?e :kg-edge/scope ?scope]
                                    [?e :kg-edge/relation ?rel]]
                                  [(vec scopes)])
                     (slots/query :carto
                                  '[:find [?rel ...]
                                    :where [?e :kg-edge/relation ?rel]]))]
        (boolean (seq rels))))))

(defn carto-edges-grouped
  "Edges incident to `node-ids` on `dir-attr` (:kg-edge/from | :kg-edge/to)
   from the :carto slot, scope-filtered when `scope` is non-nil. `scope` is
   canonicalized to its alias-set bucket (every stored :kg-edge/scope value
   resolving to the same project-id) so a path-form scope matches edges
   tagged with the bare project-id and vice-versa — closing the silent-zero
   in an earlier bug report. Returns {node-id [edge ...]}; nil when
   the slot bridge is absent.

   The store is asked by node only and the scope is filtered here. With a scope
   clause in the query the store may read every edge of the scope to find the
   few of one node: up to 2.5 s for a node with fewer than 30 edges."
  [dir-attr node-ids scope]
  (let [scopes    (set (:scopes (resolve/resolve-scope scope)))
        in-scope? (if (seq scopes)
                    (fn [[_ edge]] (contains? scopes (:kg-edge/scope edge)))
                    (constantly true))
        rows      (carto-slot-query
                   (if (= dir-attr :kg-edge/from)
                     '[:find ?n (pull ?e [:kg-edge/from :kg-edge/to :kg-edge/relation :kg-edge/confidence :kg-edge/scope
                                          :kg-edge/file :kg-edge/line :kg-edge/col :kg-edge/source-type])
                       :in $ [?n ...]
                       :where [?e :kg-edge/from ?n]]
                     '[:find ?n (pull ?e [:kg-edge/from :kg-edge/to :kg-edge/relation :kg-edge/confidence :kg-edge/scope
                                          :kg-edge/file :kg-edge/line :kg-edge/col :kg-edge/source-type])
                       :in $ [?n ...]
                       :where [?e :kg-edge/to ?n]])
                   [(vec node-ids)])]
    (when rows
      (transduce (filter in-scope?)
                 (completing (fn [m [n e]] (update m n (fnil conj []) e)))
                 {}
                 rows))))

(defn legacy-edges-grouped
  "Fallback to the datahike-backed edges API when the :carto slot is absent."
  [dir-attr node-ids scope]
  (let [[batch-sym one-sym] (if (= dir-attr :kg-edge/from)
                              ['hive-mcp.knowledge-graph.edges/batch-get-edges-from
                               'hive-mcp.knowledge-graph.edges/get-edges-from]
                              ['hive-mcp.knowledge-graph.edges/batch-get-edges-to
                               'hive-mcp.knowledge-graph.edges/get-edges-to])]
    (if-let [f (resolve/try-resolve batch-sym)]
      (rescue {} (or (f node-ids scope) {}))
      (when-let [f1 (resolve/try-resolve one-sym)]
        (into {} (map (fn [id] [id (or (f1 id scope) [])])) node-ids)))))

(defn batch-get-edges-from
  ([node-ids] (batch-get-edges-from node-ids nil))
  ([node-ids scope]
   (when-let [ids (seq node-ids)]
     (or (carto-edges-grouped :kg-edge/from ids scope)
         (legacy-edges-grouped :kg-edge/from ids scope)))))

(defn batch-get-edges-to
  ([node-ids] (batch-get-edges-to node-ids nil))
  ([node-ids scope]
   (when-let [ids (seq node-ids)]
     (or (carto-edges-grouped :kg-edge/to ids scope)
         (legacy-edges-grouped :kg-edge/to ids scope)))))

;; NOTE: the `*-with-db` edge helpers + `kg-db-snapshot` were removed with the
;; CARTO-ISO fix. They snapshotted the datahike :default conn, but carto's
;; structural edges live in the :carto datalevin slot — so branch-compare
;; queried the wrong (carto-empty) store. verify-isomorphism now reads :carto
;; directly via `collect-post-edges` (realized pre/post around the rescan).

(defn entry-ids-of
  "Extract the full set of entry-ids from a `resolve-qn-raw` result.
   Falls back to `[:entry-id]` when the plural form is absent (covers
   callers that were migrated before the duplicate-snippet hardening)."
  [resolved]
  (cond
    (nil? resolved)             []
    (seq (:entry-ids resolved)) (vec (distinct (:entry-ids resolved)))
    (:entry-id resolved)        [(:entry-id resolved)]
    :else                       []))

(defn union-edges
  "Union edges pulled from a `{id -> [edges]}` map across a seq of ids.
   Pure — the `by-id` map is expected to be the already-fetched result of
   `batch-get-edges-to`/`batch-get-edges-from`. Missing ids contribute
   nothing instead of erroring."
  [by-id ids]
  (when (seq ids)
    (vec (mapcat #(get by-id % []) ids))))

(defn relation-pred
  "Return a predicate that matches edges whose :kg-edge/relation = `rel`."
  [rel]
  (fn [edge] (= rel (:kg-edge/relation edge))))

(defn not-endpoint-in?
  "Return a predicate that keeps edges whose `endpoint-key` is NOT in
   `id-set`. Used to strip self-loops introduced by duplicate snippets
   for a single qn (edges between two ids that both resolve to the same
   qn are noise for caller/callee reporting)."
  [endpoint-key id-set]
  (fn [edge] (not (contains? id-set (get edge endpoint-key)))))

(defn dedup-edges
  "Collapse edges to one per CALL SITE, keeping the highest-confidence edge of
   each site. Edges sharing [from to relation] form one pair; within a pair:
     - edges that carry an occurrence line keep one per distinct
       [file line col] (two calls of the target from one caller are two
       sites, so two rows), and any coordinate-less aggregate edge of the pair
       folds into them,
     - a pair with no located edge collapses to its single best edge.
   A stored :depends-on edge (e.g. 0.85) and a live clj-kondo edge (0.95) for
   the same call site thus contribute ONE row, not two. `relation` is part of
   the key, so distinct-relation edges between the same pair are preserved.
   First-appearance order is preserved; ties keep the earliest edge."
  [edges]
  (let [pair-key (juxt :kg-edge/from :kg-edge/to :kg-edge/relation)
        site-key (juxt :kg-edge/file :kg-edge/line :kg-edge/col)
        located  (into #{}
                       (comp (filter #(some? (:kg-edge/line %))) (map pair-key))
                       edges)]
    (dedup/dedup-by-max-confidence
     (fn [e]
       (let [k (pair-key e)]
         (if (contains? located k)
           (into k (if (some? (:kg-edge/line e)) (site-key e) [::aggregate]))
           k)))
     :kg-edge/confidence
     (remove (fn [e] (and (nil? (:kg-edge/line e)) (contains? located (pair-key e))))
             edges))))

(defn surviving-neighbor-refs
  "Pure: edges -> [[neighbor-id confidence] ...] after the standard carto
   callers/callees filters:
     1. keep only edges with `relation`,
     2. drop self-loops where the `neighbor-key` lands inside `id-set`."
  [edges {:keys [relation neighbor-key id-set]}]
  (into []
        (comp
         (filter (relation-pred relation))
         (filter (not-endpoint-in? neighbor-key id-set))
         (map (fn [e] [(get e neighbor-key) (:kg-edge/confidence e)])))
        edges))

(defn- surviving-neighbor-edges
  "Internal companion to `surviving-neighbor-refs` retaining each source edge
   so read rows can carry call-site coordinates without changing its public
   pair-vector contract."
  [edges {:keys [relation neighbor-key id-set]}]
  (into []
        (comp
         (filter (relation-pred relation))
         (filter (not-endpoint-in? neighbor-key id-set)))
        edges))

(defn- merge-occurrence-location
  "Prefer persisted call-site coordinates over enclosing-definition location.
   Keep definition coordinates separately for consumers that need both.
   A line without a source file must not be paired with a callee definition
   file: that pair names a location which never existed."
  [row edge]
  (let [occurrence? (or (some? (:kg-edge/file edge))
                        (some? (:kg-edge/line edge))
                        (some? (:kg-edge/col edge)))]
    (cond-> row
      occurrence? (assoc :definition-file (:file row)
                         :definition-line (:line row))
      (and occurrence? (nil? (:kg-edge/file edge))) (dissoc :file)
      (some? (:kg-edge/file edge)) (assoc :file (:kg-edge/file edge))
      (some? (:kg-edge/line edge)) (assoc :line (:kg-edge/line edge))
      (some? (:kg-edge/col edge)) (assoc :col (:kg-edge/col edge))
      (some? (:kg-edge/source-type edge))
      (assoc :source-type (:kg-edge/source-type edge)))))

(defn select-neighbors
  "Filter `edges` then project each surviving `[neighbor-id confidence]`
   through `edge->row-fn` in bounded parallel. Persisted occurrence coordinates
   override enclosing-definition :file/:line and add :col when present.
   Items whose projection times out / errors return nil and are dropped; when
   any are dropped the result vector carries `{:carto/dropped n :carto/total t}`
   metadata so callers can flag the list as non-authoritative (read via
   `truncation-info`) instead of mistaking a truncated list for a complete one.

   `edge->row-fn` receives `[neighbor-id confidence]` and returns a row map.
   Kept as a parameter so tests can substitute a pure stub."
  [edges {:keys [edge->row-fn] :as opts}]
  (let [survivors (surviving-neighbor-edges (dedup-edges edges) opts)
        refs      (mapv (fn [e] [(get e (:neighbor-key opts))
                                 (:kg-edge/confidence e)])
                        survivors)]
    (if (empty? refs)
      []
      (let [rows    (into []
                          (remove nil?)
                          (wp/bounded-pmap (cfg/pmap-opts)
                                           (fn [[[nid conf] source-edge]]
                                             (some-> (edge->row-fn nid conf)
                                                     (merge-occurrence-location source-edge)))
                                           (mapv vector refs survivors)))
            dropped (- (count refs) (count rows))]
        (cond-> rows
          (pos? dropped) (with-meta {:carto/dropped dropped
                                     :carto/total   (count refs)}))))))

(defn truncation-info
  "Non-authoritative flag for a `select-neighbors` row vector. When per-item
   projection dropped neighbors (timeout/error), returns
   `{:truncated true :dropped n :total t :authoritative false}`; nil when the
   list is complete."
  [rows]
  (when-let [d (:carto/dropped (meta rows))]
    {:truncated     true
     :dropped       d
     :total         (:carto/total (meta rows))
     :authoritative false}))

;; =============================================================================
;; 1. carto-definition
;; =============================================================================

(defn normalize-ids
  "Coerce `ids` into a vector. Accepts a single id, a collection, or nil.
   Pure — extracted so `count-callers-safe`/`carto-callers` can share."
  [ids]
  (cond
    (nil? ids)  []
    (coll? ids) (vec ids)
    :else       [ids]))

(defn entry->row
  "Build a {:qn :id :file :line :confidence} row for a neighbor from its
   already-fetched snippet `entry` (nil when the snippet is missing).
   A missing entry remains visible as an unresolved edge, rather than
   disappearing from the answer or posing as an indexed definition."
  [entry neighbor-id confidence project-id]
  (let [qn       (or (resolve/extract-tag "qn:" (:tags entry)) neighbor-id)
        location (when entry (resolve/snippet->location entry project-id))]
    (cond-> {:qn         qn
             :id         neighbor-id
             :file       (:file location)
             :line       (:line location)
             :confidence confidence}
      (nil? entry) (assoc :missing-entry? true))))

(defn edge->row
  "Build a {:qn :file :line :confidence} row for a neighbor id, best-effort.
   Reads the snippet itself; prefer `entry->row` over a `prefetch-entries` map
   when projecting many neighbors."
  [neighbor-id confidence project-id]
  (entry->row (resolve/get-entry neighbor-id) neighbor-id confidence project-id))

(defn prefetch-entries
  "Snippet entries for `ids` as an {id entry} map, fetched in one batch. Empty
   map when the batch path is unavailable, so callers fall back to per-id
   reads instead of reporting missing snippets.

   When the batch DID answer, the map carries `{:carto/authoritative? true}`
   metadata: an id absent from it has no snippet in the store, and
   `neighbor-source` then answers :absent instead of sending the caller to a
   per-id read that can only repeat the miss (one wasted store round trip per
   dangling edge target, e.g. every external var a function calls). A map
   without that metadata (batch unavailable, or a test stub) keeps the per-id
   fallback."
  [ids]
  (let [ids (into [] (comp (remove nil?) (distinct)) ids)]
    (if (empty? ids)
      (with-meta {} {:carto/authoritative? true})
      (rescue {}
        (if-some [entries (resolve/get-entries ids)]
          (with-meta (into {} (map (juxt :id identity)) entries)
                     {:carto/authoritative? true})
          {})))))

(defn prefetch-status
  "Pure: what a `prefetch-entries` map says about neighbor id `nid`.

     :hit      the batch returned its snippet,
     :absent   the batch answered (see `prefetch-entries`) and holds no
               snippet for it: the store has none, so a per-id read cannot
               find one either,
     :unknown  the batch did not answer for it (unavailable, or a map that
               does not vouch for itself): read it per id.

   This is what keeps a dangling edge target from costing one store round
   trip each."
  [prefetched nid]
  (cond
    (contains? prefetched nid)                  :hit
    (:carto/authoritative? (meta prefetched))   :absent
    :else                                       :unknown))

(defn prefetched-row
  "Neighbor row for `nid` from a `prefetch-entries` map, going to the store
   per id (`edge->row-fn`, [nid conf scope] -> row) only when the batch could
   not answer for it (`prefetch-status` :unknown). A :hit is projected through
   `entry->row`; an :absent id becomes the same unresolved row `edge->row`
   would build for a missing snippet, without the round trip."
  [prefetched edge->row-fn nid conf scope]
  (case (prefetch-status prefetched nid)
    :hit     (entry->row (get prefetched nid) nid conf scope)
    :absent  (entry->row nil nid conf scope)
    :unknown (edge->row-fn nid conf scope)))

;; =============================================================================
;; Contracts. The value-object schemas describe the KG edge rows these helpers
;; read and project. `:gen/elements` pools keep generated edges on a few shared
;; node ids, so the dedup, self-loop and relation filters actually fire.
;; =============================================================================

(def NodeId
  "A KG node (snippet entry) id."
  [:string {:gen/elements ["a" "b" "c" "d" "self"]}])

(def NodeIds
  "A batch of node ids, as callers hand them over (vector, seq or set)."
  [:or [:sequential NodeId] [:set NodeId]])

(def Relation
  "A :kg-edge/relation value."
  [:keyword {:gen/elements [:depends-on :implements :contains]}])

(def EndpointKey
  "Which end of an edge names the neighbor."
  [:enum :kg-edge/from :kg-edge/to])

(def Confidence
  "A :kg-edge/confidence value."
  [:and {:gen/elements [0.0 0.5 0.85 0.9 0.95 1.0]} number?])

(def KgEdge
  "A pulled :carto slot edge. Every attr is optional: `pull` answers only the
   attrs the edge carries."
  [:map
   [:kg-edge/from {:optional true} NodeId]
   [:kg-edge/to {:optional true} NodeId]
   [:kg-edge/relation {:optional true} Relation]
   [:kg-edge/confidence {:optional true} [:maybe Confidence]]
   [:kg-edge/scope {:optional true} :string]
   [:kg-edge/file {:optional true} [:string {:gen/elements ["src/a.clj" "src/b.clj"]}]]
   [:kg-edge/line {:optional true} [:int {:gen/elements [1 2 3]}]]
   [:kg-edge/col {:optional true} [:int {:gen/elements [1 5]}]]
   [:kg-edge/source-type {:optional true} :keyword]])

(def EdgesById
  "`{node-id [edge ...]}` as the batch edge readers answer it."
  [:map-of {:gen/max 4} NodeId [:sequential {:gen/max 4} KgEdge]])

(def Scope
  "A project scope (project-id or path); nil means unscoped."
  [:maybe [:string {:gen/elements ["hive-carto" "/tmp/carto-scope"]}]])

(def NeighborOpts
  "The filter options of `surviving-neighbor-refs` (open: `select-neighbors`
   adds `:edge->row-fn`)."
  [:map
   [:relation Relation]
   [:neighbor-key EndpointKey]
   [:id-set [:set NodeId]]])

(def RowFn
  "A neighbor projection, [nid conf] -> row, or nil when it timed out or
   failed."
  [:fn {:gen/elements [(fn [nid conf] {:qn nid :confidence conf})
                       (fn [nid _conf] (when-not (= "c" nid) {:qn nid}))]}
   ifn?])

(def SelectOpts
  "`select-neighbors` options: the filter plus the row projection."
  [:map
   [:relation Relation]
   [:neighbor-key EndpointKey]
   [:id-set [:set NodeId]]
   [:edge->row-fn RowFn]])

(def NeighborRef
  "[neighbor-id confidence]; nil where the edge lacks that attr."
  [:tuple [:maybe NodeId] [:maybe Confidence]])

(def Entry
  "A snippet entry as the vector store answers it (open)."
  [:map
   [:id {:optional true} NodeId]
   [:tags {:optional true}
    [:maybe [:sequential {:gen/max 3}
             [:string {:gen/elements ["qn:a.b/c" "ns:a.b" "file:src/a/b.clj" "kind:defn"]}]]]]])

(def NeighborRow
  "A neighbor row as `entry->row` builds it."
  [:map
   [:qn :string]
   [:id NodeId]
   [:file [:maybe :string]]
   [:line [:maybe :int]]
   [:confidence [:maybe Confidence]]
   [:missing-entry? {:optional true} [:= true]]])

(def Resolved
  "A `resolve-qn-raw` result, as far as `entry-ids-of` reads it."
  [:maybe [:map
           ;; sequential, not a set: `distinct` destructures its coll with nth
           [:entry-ids {:optional true} [:maybe [:sequential NodeId]]]
           [:entry-id {:optional true} [:maybe NodeId]]]])

(def TruncationInfo
  "`truncation-info` for a row vector that lost neighbors."
  [:map {:closed true}
   [:truncated [:= true]]
   [:dropped [:int {:min 1}]]
   [:total [:int {:min 1}]]
   [:authoritative [:= false]]])

(def Prefetched
  "A `prefetch-entries` map, or a test stub of one."
  [:maybe [:map-of {:gen/max 4} NodeId Entry]])

(m/=> carto-slot-query [:=> [:cat [:vector :any] [:maybe [:sequential :any]]] :any])
(m/=> scope-has-edges? [:=> [:cat Scope] [:maybe :boolean]])
(m/=> carto-edges-grouped [:=> [:cat EndpointKey NodeIds Scope] [:maybe EdgesById]])
(m/=> legacy-edges-grouped [:=> [:cat EndpointKey NodeIds Scope] [:maybe EdgesById]])
(m/=> batch-get-edges-from [:function
                            [:=> [:cat [:maybe NodeIds]] [:maybe EdgesById]]
                            [:=> [:cat [:maybe NodeIds] Scope] [:maybe EdgesById]]])
(m/=> batch-get-edges-to [:function
                          [:=> [:cat [:maybe NodeIds]] [:maybe EdgesById]]
                          [:=> [:cat [:maybe NodeIds] Scope] [:maybe EdgesById]]])
(m/=> entry-ids-of [:=> [:cat Resolved] [:vector NodeId]])
(m/=> union-edges [:=> [:cat [:maybe EdgesById] [:maybe NodeIds]] [:maybe [:vector KgEdge]]])
(m/=> relation-pred [:=> [:cat [:maybe Relation]] fn?])
(m/=> not-endpoint-in? [:=> [:cat EndpointKey [:set NodeId]] fn?])
(m/=> dedup-edges [:=> [:cat [:sequential KgEdge]] [:vector KgEdge]])
(m/=> surviving-neighbor-refs [:=> [:cat [:sequential KgEdge] NeighborOpts] [:vector NeighborRef]])
(m/=> select-neighbors [:=> [:cat [:sequential KgEdge] SelectOpts] [:vector :map]])
(m/=> truncation-info [:=> [:cat [:maybe [:sequential :any]]] [:maybe TruncationInfo]])
(m/=> normalize-ids [:=> [:cat :any] [:vector :any]])
(m/=> entry->row [:=> [:cat [:maybe Entry] NodeId [:maybe Confidence] Scope] NeighborRow])
(m/=> edge->row [:=> [:cat NodeId [:maybe Confidence] Scope] NeighborRow])
(m/=> prefetch-entries [:=> [:cat [:maybe [:sequential [:maybe NodeId]]]] [:map-of NodeId Entry]])
(m/=> prefetch-status [:=> [:cat Prefetched [:maybe NodeId]] [:enum :hit :absent :unknown]])
(def ScopedRowFn
  "The per-id fallback of `prefetched-row`, [nid conf scope] -> row."
  [:fn {:gen/elements [(fn [nid conf _scope] {:qn nid :id nid :confidence conf :fallback? true})
                       (fn [_nid _conf _scope] nil)]}
   ifn?])

(m/=> prefetched-row [:=> [:cat Prefetched ScopedRowFn NodeId [:maybe Confidence] Scope] [:maybe :map]])
