;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.suggest.scorers.modularity
  "Modularity scorer: Newman modularity Q contribution for a single cluster.

   Implements `IClusterScorer` via the single-cluster Q contribution formula:

     Q_c = (L_c / m) - (d_c / (2m))^2

   where
     m   = |edges| in the full graph
     L_c = edges inside cluster c (both endpoints in c)
     d_c = sum of degrees of nodes in c — edges with one endpoint in c count
           once, edges with both endpoints in c count twice

   Q_c ranges over roughly [-0.5, 1.0] and is exposed raw under :modularity.

   :cohesion is density-style (internal/total) — uniform across all scorers
   per the IClusterScorer contract. Zero edges touching the cluster ⇒ 0.0,
   matching :coupling-ratio so a Pareto ranker can treat the axis as
   comparable across scorers. Earlier versions projected Q onto :cohesion;
   that broke cross-scorer composition (zero-edge graph: coupling-ratio
   gave 0.0, modularity gave 0.5).

   Pure. No external deps. Deterministic.

   Registration:
     (defmethod p/make-scorer :modularity [_] (->ModularityScorer))"
  (:require [hive-carto.artisan.carto.suggest.protocols :as p]))

;;; ============================================================================
;;; IClusterScorer impl
;;; ============================================================================

(defrecord ModularityScorer []
  p/IClusterScorer
  (score [_ cluster {:keys [edges] :as _graph}]
    (let [m         (count edges)
          internal  (count (filter (fn [[a b]] (and (cluster a) (cluster b))) edges))
          external  (count (filter (fn [[a b]]
                                     (or (and (cluster a) (not (cluster b)))
                                         (and (not (cluster a)) (cluster b))))
                                   edges))
          total     (+ internal external)
          ;; :cohesion is density-style across all scorers (contract). Zero
          ;; edges touching the cluster ⇒ 0.0, matching coupling-ratio so a
          ;; Pareto ranker can treat the axis as comparable.
          cohesion  (if (zero? total) 0.0 (/ (double internal) total))
          ;; Newman Q stays under :modularity (range ~[-0.5, 1.0]). Callers
          ;; that want it as the cohesion axis can re-project; we no longer
          ;; do it for them — that was the source of the cross-scorer
          ;; semantic break.
          dc        (reduce + 0 (for [[a b] edges
                                      :when (or (cluster a) (cluster b))]
                                  (if (and (cluster a) (cluster b)) 2 1)))
          q         (if (zero? m)
                      0.0
                      (- (/ (double internal) m)
                         (Math/pow (/ (double dc) (* 2.0 m)) 2)))]
      {:modularity q
       :cohesion   cohesion
       :coupling   (- 1.0 cohesion)
       :size       (count cluster)})))

(defmethod p/make-scorer :modularity
  [_]
  (->ModularityScorer))
