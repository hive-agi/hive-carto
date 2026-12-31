;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-init-trifecta-test
  "Schema-derived facet for `addon-ctor`, driven by its `m/=>` contract.
   Constructing is pure: no port is installed until `initialize!`, so the
   facet only observes the constructed addon's static surface."
  (:require [hive-addon.protocol :as proto]
            [hive-schemas.test :as hst]
            [hive-carto.carto-init :as ci]
            [hive-carto.test-support.contract-io :as cio]))

;; THEOREM: every constructed addon is the uninitialised hive.carto addon.
(hst/deftrifecta-from-schema addon-ctor-builds-hive-carto
  ci/addon-ctor
  {:in  (cio/in #'ci/addon-ctor)
   :out (cio/out #'ci/addon-ctor)
   :rel (fn [_ a]
          (and (= "hive.carto" (proto/addon-id a))
               (= :down (:status (proto/health a)))
               (contains? (proto/capabilities a) :tools)))
   :num-tests 50
   :n-cases 4})
