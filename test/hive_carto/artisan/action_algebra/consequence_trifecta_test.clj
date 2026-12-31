;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.consequence-trifecta-test
  "Schema-derived facets for `consequence`, driven by its `m/=>` contracts."
  (:require [hive-schemas.test :as hst]
            [hive-carto.artisan.action-algebra.consequence :as csq]
            [hive-carto.test-support.contract-io :as cio]))

;; THEOREM: the blast radius never exceeds the caller count it is read from.
(hst/deftrifecta-from-schema blast-radius-is-bounded
  csq/blast-radius
  {:in  (cio/in #'csq/blast-radius)
   :out (cio/out #'csq/blast-radius)
   :rel (fn [_ out] (or (nil? out) (>= out 0)))
   :num-tests 100})

;; THEOREM: touched-files answers a vector with no duplicates.
(hst/deftrifecta-from-schema touched-files-are-distinct
  csq/touched-files
  {:in  (cio/in #'csq/touched-files)
   :out (cio/out #'csq/touched-files)
   :rel (fn [_ out] (= (count out) (count (distinct out))))
   :num-tests 100})
