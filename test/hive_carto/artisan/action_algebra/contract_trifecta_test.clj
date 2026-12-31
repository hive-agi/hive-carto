;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.contract-trifecta-test
  "Schema-derived facets for `contract` (provenance algebra), driven by its
   `m/=>` contracts."
  (:require [hive-schemas.test :as hst]
            [hive-carto.artisan.action-algebra.contract :as contract]
            [hive-carto.test-support.contract-io :as cio]))

;; The discharge ceiling of each kind, lowest first (contract's own order:
;; static evidence discharges nothing, runtime samples structural, a declared
;; contract up to proof).
(def ^:private ceiling {:inferred-static 0 :inferred-runtime 1 :declared 2})

;; THEOREM: the weakest provenance has a ceiling no higher than any present
;; input's, and is itself one of the inputs.
(hst/deftrifecta-from-schema weakest-is-a-lower-bound
  contract/weakest
  {:in  (cio/in #'contract/weakest)
   :out (cio/out #'contract/weakest)
   :rel (fn [[ps] out]
          (let [present (remove nil? ps)]
            (if (empty? present)
              (nil? out)
              (and (some #{out} present)
                   (every? #(<= (ceiling (:provenance/kind out)) (ceiling (:provenance/kind %)))
                           present)))))
   :num-tests 100})

;; THEOREM: kind-of names one of the three provenance kinds, and a provenance
;; value reads back its own kind.
(hst/deftrifecta-from-schema kind-of-reads-the-kind
  contract/kind-of
  {:in  (cio/in #'contract/kind-of)
   :out (cio/out #'contract/kind-of)
   :rel (fn [[p] out]
          (or (not (contract/provenance? p)) (= out (:provenance/kind p))))
   :num-tests 100})
