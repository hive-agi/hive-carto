;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.read.cut-edges
  "compute-cut-edges: conformal-mapping cut analysis for ns-extraction.

   Models edges via closed CutEdge ADT. Returns hive-dsl ROP value."
  (:require [clojure.string :as str]
            [hive-dsl.adt :refer [defadt]]
            [hive-carto.artisan.carto.read.resolve :as resolve]
            [hive-carto.artisan.carto.read.edge-helpers :as edges]
            [hive-contracts.registry :as contracts]
            [hive-carto.artisan.carto.read.scope-catalog :as catalog]))

(defadt CutEdge
  "Cut analysis edge: classifies a KG :depends-on edge relative to an
   extraction set. Closed sum type — any new variant additions ripple to
   `adt-case` consumers via compile-time exhaustiveness checks."
  [:cut-edge/internal {:from string? :to string?}]
  [:cut-edge/outbound {:from string? :to string?}]
  [:cut-edge/inbound  {:from string? :to string?}])

(defn ns-of
  "Extract the namespace portion from a qualified name.
   `foo.bar/baz` -> `\"foo.bar\"`. Returns nil for un-qualified names."
  [qn]
  (when (and qn (string? qn))
    (when-let [i (str/last-index-of qn "/")]
      (subs qn 0 i))))

(defn entry-id->qn
  "Resolve a KG entry-id to its `qn:` tag value via cold resolve/get-entry, or nil
   when the entry is missing / has no qn tag. Pure cache miss is silent —
   callers handle nil by skipping the edge from the response (well-typed
   edges only reach the public ROP)."
  [entry-id]
  (when entry-id
    (when-let [e (resolve/get-entry entry-id)]
      (resolve/extract-tag "qn:" (:tags e)))))

(defn edges-for-relation
  "Filter a coll of KG edges to a single relation keyword (e.g.
   :depends-on)."
  [edges relation]
  (filter #(= relation (:kg-edge/relation %)) edges))

(defn partition-edges
  "Pure: classify a stream of KG :depends-on edges into the three CutEdge
   variants relative to `in-set-ids` (the entry-ids of the extraction set).

   Inputs:
     outgoing-edges — every :depends-on edge whose :from is in the set
     incoming-edges — every :depends-on edge whose :to   is in the set
     in-set-ids     — set of entry-ids belonging to the extraction set
     id->qn         — map of in-set entry-id -> qn (cheap lookup, pre-built)
     resolve-qn-fn  — fn entry-id -> qn for ids OUTSIDE the set (cold hit)

   Returns: {:internal #{CutEdge} :outbound #{CutEdge} :inbound #{CutEdge}}.
   Sets (not vectors) — duplicates collapse, callers vectorize for output.

   Invariant: an edge with both endpoints in the set is classified as
   :internal exactly once. We see it twice (once via outgoing, once via
   incoming), so the incoming pass skips it via `(contains? in-set-ids
   from-id)` -> already counted."
  [outgoing-edges incoming-edges in-set-ids id->qn resolve-qn-fn]
  (let [internal* (volatile! #{})
        outbound* (volatile! #{})
        inbound*  (volatile! #{})]
    ;; Outgoing pass: :from is always in-set. Classify by :to membership.
    (doseq [e (edges-for-relation outgoing-edges :depends-on)]
      (let [from-id (:kg-edge/from e)
            to-id   (:kg-edge/to e)
            from-qn (id->qn from-id)
            to-qn   (or (id->qn to-id) (resolve-qn-fn to-id))]
        (when (and from-qn to-qn)
          (if (contains? in-set-ids to-id)
            (vswap! internal* conj
                    (cut-edge :cut-edge/internal {:from from-qn :to to-qn}))
            (vswap! outbound* conj
                    (cut-edge :cut-edge/outbound {:from from-qn :to to-qn}))))))
    ;; Incoming pass: :to is always in-set. Skip when :from is also in-set
    ;; (already counted as :internal in the outgoing pass).
    (doseq [e (edges-for-relation incoming-edges :depends-on)]
      (let [from-id (:kg-edge/from e)
            to-id   (:kg-edge/to e)]
        (when-not (contains? in-set-ids from-id)
          (let [to-qn   (id->qn to-id)
                from-qn (resolve-qn-fn from-id)]
            (when (and from-qn to-qn)
              (vswap! inbound* conj
                      (cut-edge :cut-edge/inbound {:from from-qn :to to-qn})))))))
    {:internal @internal*
     :outbound @outbound*
     :inbound  @inbound*}))

(defn adt->row
  "Strip CutEdge ADT envelope (:adt/type, :adt/variant) for the public
   JSON-friendly response. Preserves only `{:from :to}`."
  [edge]
  {:from (:from edge) :to (:to edge)})

(defn resolve-set-ids
  "Resolve every qn in `qns` to an entry-id via `resolve/resolve-qn-raw`. Returns
   either {:ok {:qn->id {qn entry-id}}} on full coverage, or short-
   circuits to {:error :form-not-in-kg :qn <missing>} on the FIRST miss
   so callers see a deterministic failure point."
  [qns project-id]
  (loop [remaining qns
         qn->id    {}]
    (if (empty? remaining)
      {:ok {:qn->id qn->id}}
      (let [qn (first remaining)]
        (if-let [eid (:entry-id (resolve/resolve-qn-raw qn project-id))]
          (recur (rest remaining) (assoc qn->id qn eid))
          {:error :form-not-in-kg :qn qn})))))

(defn min-cut-analysis
  "True min-cut capacity between the extraction set and its incident
   neighborhood over the partitioned edge rows (GAV2-2.3). Unit capacity
   per edge. Returns {:flow-value :cut-edges :algo} on success,
   {:error ...} on solver failure, nil when there is no outside boundary."
  [in-set-qns internal-rows outbound-rows inbound-rows]
  (let [rows    (concat internal-rows outbound-rows inbound-rows)
        gedges  (map #(assoc % :relation :depends-on) rows)
        in-set  (set in-set-qns)
        outside (->> rows (mapcat (juxt :from :to)) (remove in-set) set)]
    (when (and (seq in-set) (seq outside))
      (let [res (contracts/group-min-cut gedges (constantly 1.0) in-set outside)]
        (if (contains? res :ok)
          (let [{:keys [flow-value cut-edges algo]} (:ok res)]
            {:flow-value flow-value
             :cut-edges  (mapv #(select-keys % [:from :to :weight]) cut-edges)
             :algo       algo})
          {:error (or (:err res) res)})))))

(defn compute-cut-edges
  "Conformal-mapping cut analysis: partition KG :depends-on edges incident
   to the extraction set `qns`.

   Params: {:qns [qualified-name-string ...] :scope project-id}

   Returns (hive-dsl ROP — see `hive-dsl.result`):

     {:ok {:internal          [{:from qn :to qn} ...]
           :outbound          [{:from qn :to qn} ...]   ;; in-set -> outside
           :inbound           [{:from qn :to qn} ...]   ;; outside -> in-set
           :requires-needed   #{ns ...}                  ;; outbound target nss
           :callers-to-update #{ns ...}                  ;; inbound source  nss
           :min-cut           {:flow-value double        ;; when a boundary exists
                               :cut-edges  [{:from :to :weight} ...]
                               :algo       kw}}}

     {:error :form-not-in-kg :qn \"<missing-qn>\"}   ;; first unresolved qn

   Pure with respect to the KG: no writes, only `resolve/resolve-qn-raw`,
   `edges/batch-get-edges-from`, `edges/batch-get-edges-to`, and one `resolve/query-memory`
   scan to build the entry-id→qn cache (bypasses the broken
   `carto-facade/resolve/get-entry-by-id` — see qdrant-client retrieveAsync
   arity mismatch). Run inside the shared `qn-query-gate` +
   `mcp-tool-budget-ms` budget so concurrent carto_* tool invocations
   stay predictable."
  [{:keys [qns scope]}]
  (let [project-id scope
        qns        (vec (distinct qns))]
    (cond
      (empty? qns)
      {:error :empty-qns}

      :else
      (resolve/run-budgeted
       :carto-cut-edges
       (fn []
         (let [resolved (resolve-set-ids qns project-id)]
           (if (contains? resolved :error)
             resolved
             (let [qn->id        (get-in resolved [:ok :qn->id])
                   in-set-ids    (set (vals qn->id))
                   id->qn        (into {} (map (fn [[k v]] [v k])) qn->id)
                   out-by-id     (or (edges/batch-get-edges-from in-set-ids) {})
                   in-by-id      (or (edges/batch-get-edges-to   in-set-ids) {})
                   outgoing      (mapcat val out-by-id)
                   incoming      (mapcat val in-by-id)
                   ;; One-shot scan → {entry-id -> qn} for resolving the
                   ;; outside endpoints of every incident edge. Replaces
                   ;; N broken resolve/get-entry-by-id calls. Cross-project
                   ;; (project-id nil): incident edges are fetched cross-project
                   ;; (batch-get-edges-* arity-1, no scope filter), so outside
                   ;; endpoints can live in ANY project — a scoped scan would
                   ;; drop them and silently under-count :outbound/:inbound
                   ;; (the path-form scope silent-zero, kanban 20260615025625).
                   all-entries   (let [outside (remove in-set-ids
                                                     (mapcat (juxt :kg-edge/from :kg-edge/to)
                                                             (concat outgoing incoming)))]
                                 ;; Exactly the endpoints of the incident edges, read by id
                                 ;; in batches, wherever they live. It was a 20000-row scroll
                                 ;; over EVERY scope that missed any endpoint past its first
                                 ;; 20000 rows. A store that cannot batch-read keeps the
                                 ;; scroll, projected to the tags it uses.
                                 (if-let [named (catalog/ids->qn outside)]
                                   (mapv (fn [[id qn]] {:id id :tags [(str "qn:" qn)]}) named)
                                   (resolve/query-memory ["carto"] nil :limit 20000
                                                         :output-fields ["tags"])))
                   id->qn-all    (into {}
                                       (keep (fn [e]
                                               (when-let [qn (resolve/extract-tag "qn:" (:tags e))]
                                                 [(:id e) qn])))
                                       all-entries)
                   resolve-qn-fn (fn [id] (get id->qn-all id))
                   {:keys [internal outbound inbound]}
                   (partition-edges outgoing incoming
                                    in-set-ids id->qn resolve-qn-fn)
                   to-rows       (fn [s] (mapv adt->row s))
                   internal-rows (to-rows internal)
                   outbound-rows (to-rows outbound)
                   inbound-rows  (to-rows inbound)
                   req-needed    (->> outbound-rows
                                      (keep #(ns-of (:to %)))
                                      set)
                   callers-upd   (->> inbound-rows
                                      (keep #(ns-of (:from %)))
                                      set)
                   min-cut       (min-cut-analysis (keys qn->id)
                                                   internal-rows outbound-rows inbound-rows)]
               {:ok (cond-> {:internal          internal-rows
                             :outbound          outbound-rows
                             :inbound           inbound-rows
                             :requires-needed   req-needed
                             :callers-to-update callers-upd}
                      min-cut (assoc :min-cut min-cut))}))))
       {:error :budget-exhausted}))))

;; =============================================================================
;; 7. verify-isomorphism
;;
;; Post-refactor call-graph integrity check — the conformal mapping verification.
;;
;; Given a pre-refactor edge snapshot + list of changed files, this:
;;   1. Triggers an incremental rescan of the changed files (via
;;      `hive-carto.cartography.scan/scan-files!`) so the KG reflects
;;      the current disk state.
;;   2. Rebuilds the post-refactor :depends-on edge set for every qn that
;;      participated in the pre-refactor graph (union of all :from + :to qns).
;;   3. Compares the two sets and classifies faults:
;;        :iso/broken-edge       — pre-edge whose :callee no longer resolves
;;        :iso/missing-require   — post-edge (u→v) whose caller ns does not
;;                                 require the callee ns
;;        :iso/orphaned-reexport — qn that had callers in pre but has zero
;;                                 callers in post AND re-exports a form of
;;                                 the same short-name from another ns
;;        :iso/new-edge          — edge present in post but absent from pre
;;                                 (unexpected dependency introduced)
;;
;; The response is a hive-dsl ROP value: `{:ok ...}` on isomorphism,
;; `{:err ...}` with fault lists otherwise. All fault variants live inside
;; the closed `IsoFault` ADT so exhaustiveness checks survive future
;; additions.
;; =============================================================================

