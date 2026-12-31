;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.merge-gate-trifecta-test
  "Schema-derived facets for `merge-gate`, driven by its `m/=>` contracts."
  (:require [hive-schemas.test :as hst]
            [hive-carto.artisan.action-algebra.merge-gate :as gate]
            [hive-carto.test-support.contract-io :as cio]))

;; THEOREM: only an :auto merge can be :ready, and :ready is what ready? reads.
(hst/deftrifecta-from-schema gate-decision-only-readies-auto
  gate/gate-decision
  {:in  (cio/in #'gate/gate-decision)
   :out (cio/out #'gate/gate-decision)
   :rel (fn [[mr _] out]
          (and (or (not= :ready (:decision out)) (= :auto (:status mr)))
               (= (gate/ready? out) (= :ready (:decision out)))))
   :num-tests 100})
