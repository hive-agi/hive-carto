;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.pipeline-trifecta-test
  "Schema-derived facets for `pipeline`, driven by its `m/=>` contracts."
  (:require [hive-schemas.test :as hst]
            [hive-carto.artisan.action-algebra.pipeline :as pl]
            [hive-carto.test-support.contract-io :as cio]))

;; THEOREM: a rebound symbol is bound at least twice in the binding vector.
(hst/deftrifecta-from-schema rebound-symbols-are-bound-twice
  pl/rebound-symbols
  {:in  (cio/in #'pl/rebound-symbols)
   :out (cio/out #'pl/rebound-symbols)
   :rel (fn [[bv] out]
          (let [counts (frequencies (map first (pl/binding-pairs bv)))]
            (every? #(>= (get counts % 0) 2) out)))
   :num-tests 100})

;; THEOREM: return-shape preservation is ok exactly when nothing leaked.
(hst/deftrifecta-from-schema preserve-return-shape-ok-iff-no-leak
  pl/preserve-return-shape
  {:in  (cio/in #'pl/preserve-return-shape)
   :out (cio/out #'pl/preserve-return-shape)
   :rel (fn [_ out] (= (:ok? out) (empty? (:leaked out))))
   :num-tests 100})
