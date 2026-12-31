;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.suggest.rankers.simple
  "Simple-cohesion ranker: sort scored clusters by :cohesion desc, apply :limit.

   Implements `IClusterRanker` with a single-metric policy — cohesion descending,
   truncated to `:limit` (default 5). Ties are broken by insertion order because
   Clojure's `sort-by` is a stable sort (backed by `java.util.Arrays/sort` on an
   Object[] array, which is guaranteed stable per the JDK contract).

   Pure. No external deps. No enrichment — input map shape is preserved as
   required by the IClusterRanker contract.

   Registration:
     (defmethod p/make-ranker :simple-cohesion [_] (->SimpleCohesionRanker))"
  (:require [hive-carto.artisan.carto.suggest.protocols :as p]))

;;; ============================================================================
;;; IClusterRanker impl
;;; ============================================================================

(defrecord SimpleCohesionRanker []
  p/IClusterRanker
  (rank [_ scored {:keys [limit]}]
    (->> scored
         (sort-by (comp :cohesion :metrics) >)
         (take (or limit 5))
         vec)))

(defmethod p/make-ranker :simple-cohesion
  [_]
  (->SimpleCohesionRanker))
