;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.read.implements
  "carto-implements: outgoing :implements edges (protocol implementations)."
  (:require [hive-carto.carto-editing.errors :as cerr]
            [hive-carto.carto-editing.protocols :as cp]
            [hive-carto.artisan.carto.read.resolve :as resolve]
            [hive-carto.artisan.carto.read.edge-helpers :as edges]))

(defn- row->protocol-row
  "Project a neighbor row into the `carto-implements` shape, renaming
   `:qn` -> `:protocol-qn` and dropping fields the caller does not need."
  [row]
  {:protocol-qn (:qn row)
   :id          (:id row)
   :file        (:file row)
   :line        (:line row)})

(defn- carto-implements-rows
  "Compose the row list for `carto-implements` given an already-fetched
   `by-id` edge map."
  [entry-ids by-id project-id]
  (let [outgoing     (edges/union-edges by-id entry-ids)
        edge->row-fn (fn [nid conf] (edges/edge->row nid conf project-id))]
    (->> (edges/select-neighbors outgoing
                           {:relation     :implements
                            :neighbor-key :kg-edge/to
                            :id-set       #{}
                            :edge->row-fn edge->row-fn})
         (mapv row->protocol-row))))

(defn carto-implements
  "Return outgoing :implements edges for `qn` as [{:protocol-qn :file :line}]."
  [{:keys [qn scope]}]
  (let [project-id scope]
    (resolve/run-budgeted
     :carto-implements
     (fn []
       (if-let [resolved (cp/resolve-qn resolve/default-resolver qn project-id)]
         (let [entry-ids (edges/entry-ids-of resolved)
               by-id     (or (edges/batch-get-edges-from entry-ids project-id) {})
               rows      (carto-implements-rows entry-ids by-id project-id)]
           (cerr/attach-result rows
                               (cerr/carto-ok {:qn qn :count (count rows)})))
         (cerr/attach-result
          []
          (cerr/carto-err :carto/no-carto {:qn qn :project-id project-id}))))
     [])))

;; =============================================================================
;; 5. carto-search
;; =============================================================================

