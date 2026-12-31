;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.law-trifecta-test
  "Schema-derived facets for `law`, driven by its `m/=>` contracts."
  (:require [hive-schemas.test :as hst]
            [hive-carto.artisan.action-algebra.law :as law]
            [hive-carto.test-support.contract-io :as cio]))

;; THEOREM: the gate blocks exactly on its critical violations, and every
;; blocking violation is among the reported ones.
(hst/deftrifecta-from-schema check-blocks-on-critical
  law/check
  {:in  (cio/in #'law/check)
   :out (cio/out #'law/check)
   :rel (fn [_ {:keys [violations blocking ok?]}]
          (and (= ok? (empty? blocking))
               (every? (set violations) blocking)
               (every? #(= :critical (:law/severity %)) blocking)))
   :num-tests 60
   :n-cases 4})
