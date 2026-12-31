;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.candidate.partition-schema-trifecta-test
  (:require
   [hive-carto.candidate.partition :as partition]
   [hive-schemas.test :as schemas-test]))

(schemas-test/deftrifecta-from-schema partition-hard-constraints-value
  clojure.core/identity
  {:in partition/HardConstraints
   :out partition/HardConstraints
   :rel =
   :mutation false
   :num-tests 40})

(schemas-test/deftrifecta-from-schema partition-generation-options-value
  clojure.core/identity
  {:in partition/GenerationOptions
   :out partition/GenerationOptions
   :rel =
   :mutation false
   :num-tests 40})

(schemas-test/deftrifecta-from-schema partition-layout-candidate-value
  clojure.core/identity
  {:in partition/LayoutCandidate
   :out partition/LayoutCandidate
   :rel =
   :mutation true
   :num-tests 40})
