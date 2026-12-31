;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.candidate.schema-trifecta-test
  "Generated verification for the candidate-search value contracts."
  (:require [hive-carto.candidate.certified-action :as certified]
            [hive-carto.candidate.hydration :as hydration]
            [hive-carto.candidate.objective :as objective]
            [hive-schemas.test :as schemas-test]
            [hive-carto.candidate.action-source]))

(schemas-test/deftrifecta-from-schema exact-source-value
  clojure.core/identity
  {:in hydration/ExactSource
   :out hydration/ExactSource
   :rel =
   :mutation true
   :num-tests 40})

(schemas-test/deftrifecta-from-schema hydrated-form-value
  clojure.core/identity
  {:in hydration/HydratedForm
   :out hydration/HydratedForm
   :rel =
   :mutation true
   :num-tests 40})

(schemas-test/deftrifecta-from-schema certified-action-value
  clojure.core/identity
  {:in certified/CertifiedAction
   :out certified/CertifiedAction
   :rel =
   :mutation true
   :num-tests 40})

(schemas-test/deftrifecta-from-schema objective-graph-value
  clojure.core/identity
  {:in objective/Graph
   :out objective/Graph
   :rel =
   :mutation true
   :num-tests 40})
