;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.candidate.pareto-schema-trifecta-test
  (:require
   [hive-carto.candidate.pareto :as pareto]
   [hive-schemas.test :as schemas-test]))

(schemas-test/deftrifecta-from-schema pareto-point-value
  clojure.core/identity
  {:in pareto/ParetoPoint
   :out pareto/ParetoPoint
   :rel =
   :mutation true
   :num-tests 40})

(schemas-test/deftrifecta-from-schema pareto-search-options-value
  clojure.core/identity
  {:in pareto/SearchOptions
   :out pareto/SearchOptions
   :rel =
   :mutation true
   :num-tests 40})

(schemas-test/deftrifecta-from-schema pareto-search-report-value
  clojure.core/identity
  {:in pareto/SearchReport
   :out pareto/SearchReport
   :rel =
   :mutation true
   :num-tests 40})
