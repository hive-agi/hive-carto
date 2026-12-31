;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.read.callees
  "carto-callees: outgoing :depends-on edges + batch-call-edges-by-qn."
  (:require [hive-carto.carto-editing.errors :as cerr]
            [hive-carto.artisan.carto.read.resolve :as resolve]
            [hive-carto.artisan.carto.read.edge-helpers :as edges]
            [hive-carto.artisan.carto.read.neighbors :as neighbors]
            [hive-carto.artisan.carto.read.scope-catalog :as catalog]))

(defn carto-callees
  "Return outgoing :depends-on edges for `qn` as [{:qn :file :line :confidence}].
   Empty vec + ::cerr/result meta when the qn has no carto entry."
  [{:keys [qn scope] :as params}]
  (resolve/run-budgeted
   :carto-callees
   (fn []
     (if-let [rows (neighbors/neighbor-rows :out params)]
       (cerr/attach-result rows
                           (cerr/carto-ok (merge {:qn qn :count (count rows)}
                                                 (edges/truncation-info rows))))
       (cerr/attach-result
        []
        (cerr/carto-err :carto/no-carto {:qn qn :project-id scope}))))
   []))

(defn batch-call-edges-by-qn
  "Batched call-edge fetch for many qns under a single gate hold.

   Replaces the O(N gate-trip) pattern of calling carto-callers/carto-callees
   per qn — that pattern serializes through qn-query-gate and degrades into
   30-min hangs at 5000-row enumerations (see keystone detector incident).

   Single bulk carto-entry fetch builds qn↔id maps; then ONE edges/batch-get-edges-from
   + ONE edges/batch-get-edges-to covers every qn at once.

   Params
     :qns              seq of qn strings to resolve edges for.
     :scope            project-id or path.
     :caller-relations edge relations that count as callers for `:qn->callers`
                       (default `[:depends-on]`, union semantics). Pass
                       `[:depends-on :def-alias]` for reachability that follows
                       re-export facades (dead-code detector). `:qn->caller-cnt`
                       is always :depends-on only (keystone reverse-impact).
     :with-implements? when true, also return `:qn->implements` derived from the
                       SAME from-edge fetch (no extra round-trip).

   Returns
     {:qn->callees    {qn-str [callee-qn-str ...]}    ; :depends-on
      :qn->callers    {qn-str [caller-qn-str ...]}    ; union of :caller-relations
      :qn->caller-cnt {qn-str int}                    ; :depends-on edge count
      :qn->implements {qn-str [protocol-qn-str ...]}} ; only with :with-implements?

   Self-loops + edges to other ids of the same qn are excluded
   (mirrors carto-callers/callees `edges/select-neighbors` semantics).

   Cross-project callees fall through to the neighbor-id when no carto entry
   is present in the project's bulk fetch; implements targets additionally
   resolve cross-project via `resolve/get-entry` (mirrors `edge->row`)."
  [{:keys [qns scope caller-relations with-implements?]}]
  (let [project-id  scope
        qn-set      (set qns)
        caller-rels (or (seq caller-relations) [:depends-on])]
    (resolve/run-budgeted
     :batch-call-edges-by-qn
     (fn []
       (let [bulk        (or (let [info (catalog/scope-info (:scopes (resolve/resolve-scope scope)))]
                             ;; The scope's cached naming map (`scope-catalog`): the tags
                             ;; and project-id of EVERY row, read page by page once per
                             ;; scope write, instead of a 20000-row scroll per call.
                             (mapv (fn [[id {:keys [qn]}]] {:id id :tags [(str "qn:" qn)]}) info))
                           [])
             id->qn      (into {}
                               (keep (fn [e]
                                       (when-let [qn (resolve/extract-tag "qn:" (:tags e))]
                                         [(:id e) qn])))
                               bulk)
             qn->ids     (reduce (fn [acc e]
                                   (let [qn (resolve/extract-tag "qn:" (:tags e))]
                                     (if (contains? qn-set qn)
                                       (update acc qn (fnil conj []) (:id e))
                                       acc)))
                                 {} bulk)
             all-ids     (vec (mapcat val qn->ids))
             from-edges  (or (edges/batch-get-edges-from all-ids project-id) {})
             to-edges    (or (edges/batch-get-edges-to   all-ids project-id) {})
             dep?        (edges/relation-pred :depends-on)
             caller?     (apply some-fn (map edges/relation-pred caller-rels))
             impl?       (edges/relation-pred :implements)
             impl-qn     (fn [tgt-id]
                           (or (id->qn tgt-id)
                               (some->> tgt-id resolve/get-entry :tags
                                        (resolve/extract-tag "qn:"))
                               tgt-id))
             qn->callees (into {}
                               (map (fn [[qn ids]]
                                      (let [own-ids (set ids)
                                            callees (for [id    ids
                                                          edge  (get from-edges id [])
                                                          :when (dep? edge)
                                                          :let  [tgt-id (:kg-edge/to edge)]
                                                          :when (and tgt-id (not (own-ids tgt-id)))
                                                          :let  [tgt-qn (or (id->qn tgt-id) tgt-id)]
                                                          :when tgt-qn]
                                                      tgt-qn)]
                                        [qn (vec (distinct callees))])))
                               qn->ids)
             qn->callers (into {}
                               (map (fn [[qn ids]]
                                      (let [own-ids (set ids)
                                            callers (for [id    ids
                                                          edge  (get to-edges id [])
                                                          :when (caller? edge)
                                                          :let  [src-id (:kg-edge/from edge)]
                                                          :when (and src-id (not (own-ids src-id)))
                                                          :let  [src-qn (or (id->qn src-id) src-id)]
                                                          :when src-qn]
                                                      src-qn)]
                                        [qn (vec (distinct callers))])))
                               qn->ids)
             qn->ccnt    (into {}
                               (map (fn [[qn ids]]
                                      (let [own-ids (set ids)]
                                        [qn
                                         (apply +
                                                (map (fn [id]
                                                       (count (filter (fn [e]
                                                                        (and (dep? e)
                                                                             (not (own-ids (:kg-edge/from e)))))
                                                                      (get to-edges id []))))
                                                     ids))])))
                               qn->ids)
             qn->impls   (when with-implements?
                           (into {}
                                 (map (fn [[qn ids]]
                                        (let [own-ids (set ids)
                                              impls   (for [id    ids
                                                            edge  (get from-edges id [])
                                                            :when (impl? edge)
                                                            :let  [tgt-id (:kg-edge/to edge)]
                                                            :when (and tgt-id (not (own-ids tgt-id)))
                                                            :let  [tgt-qn (impl-qn tgt-id)]
                                                            :when tgt-qn]
                                                        tgt-qn)]
                                          [qn (vec (distinct impls))])))
                                 qn->ids))]
         (cerr/attach-result
          (cond-> {:qn->callees qn->callees
                   :qn->callers qn->callers
                   :qn->caller-cnt qn->ccnt}
            with-implements? (assoc :qn->implements (or qn->impls {})))
          (cerr/carto-ok {:qns-count (count qns) :ids-count (count all-ids)}))))
     (cond-> {:qn->callees {} :qn->callers {} :qn->caller-cnt {}}
       with-implements? (assoc :qn->implements {})))))

;; =============================================================================
;; 4. carto-implements
;; =============================================================================
