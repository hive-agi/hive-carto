;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.suggest.scorers.coupling
  "Coupling-ratio scorer: classical cohesion/coupling from the cluster's
   internal-vs-external edge split.

   Metrics (normalized to [0, 1]):
     :cohesion = internal / (internal + external)
     :coupling = 1 - cohesion
     :size     = (count cluster)

   `internal` counts edges with BOTH endpoints in `cluster`.
   `external` counts edges with exactly ONE endpoint in `cluster`
   (cross-boundary edges). Edges wholly outside the cluster are ignored.

   Edge cases:
     - Empty cluster or zero-edge graph → total = 0, so cohesion = 0.0
       and coupling = 1.0 (a cluster with no internal edges is maximally
       coupled by definition). :size reflects the actual (count cluster).

   Purity: the function is pure. No I/O, no global state. Deterministic.

   Note: :conductance is NOT emitted here — this scorer covers cohesion and
   coupling only. A dedicated conductance scorer (or a composing scorer)
   is responsible for that metric.

   Registration:
     (defmethod p/make-scorer :coupling-ratio [_] (->CouplingRatioScorer))"
  (:require [hive-carto.artisan.carto.suggest.protocols :as p]))

;;; ============================================================================
;;; IClusterScorer impl
;;; ============================================================================

(defrecord CouplingRatioScorer []
  p/IClusterScorer
  (score [_ cluster {:keys [edges]}]
    (let [internal (count (filter (fn [[a b]] (and (cluster a) (cluster b))) edges))
          external (count (filter (fn [[a b]]
                                    (or (and (cluster a) (not (cluster b)))
                                        (and (not (cluster a)) (cluster b))))
                                  edges))
          total    (+ internal external)
          cohesion (if (zero? total) 0.0 (/ (double internal) total))]
      {:cohesion cohesion
       :coupling (- 1.0 cohesion)
       :size     (count cluster)})))

(defmethod p/make-scorer :coupling-ratio
  [_]
  (->CouplingRatioScorer))
