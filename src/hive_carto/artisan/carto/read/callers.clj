;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.read.callers
  "carto-callers: incoming :depends-on edges for a qn."
  (:require [hive-carto.carto-editing.errors :as cerr]
            [hive-carto.artisan.carto.read.resolve :as resolve]
            [hive-carto.artisan.carto.read.edge-helpers :as edges]
            [hive-carto.artisan.carto.read.neighbors :as neighbors]))

(defn carto-callers
  "Return incoming :depends-on edges for `qn` as [{:qn :file :line :confidence}].
   Empty vec + ::cerr/result meta when the qn has no carto entry."
  [{:keys [qn scope] :as params}]
  (resolve/run-budgeted
   :carto-callers
   (fn []
     (if-let [rows (neighbors/neighbor-rows :in params)]
       (cerr/attach-result rows
                           (cerr/carto-ok (merge {:qn qn :count (count rows)}
                                                 (edges/truncation-info rows))))
       (cerr/attach-result
        []
        (cerr/carto-err :carto/no-carto {:qn qn :project-id scope}))))
   []))

;; =============================================================================
;; 3. carto-callees
;; =============================================================================

