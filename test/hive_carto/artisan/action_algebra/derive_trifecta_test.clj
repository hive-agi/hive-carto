;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.derive-trifecta-test
  "Schema-derived facets for `derive`, driven by its `m/=>` contracts."
  (:require [clojure.string :as str]
            [hive-schemas.test :as hst]
            [hive-carto.artisan.action-algebra.derive :as derive]
            [hive-carto.test-support.contract-io :as cio]))

;; THEOREM: split-qn is the inverse of joining on the first slash.
(hst/deftrifecta-from-schema split-qn-round-trips
  derive/split-qn
  {:in  (cio/in #'derive/split-qn)
   :out (cio/out #'derive/split-qn)
   :rel (fn [[qn] [ns-part nm]] (= qn (str ns-part "/" nm)))
   :num-tests 100})

;; THEOREM: a form that refers to a symbol mentions its name in the source.
(hst/deftrifecta-from-schema form-refs-implies-mention
  derive/form-refs?
  {:in  (cio/in #'derive/form-refs?)
   :out (cio/out #'derive/form-refs?)
   :rel (fn [[src sym] out] (or (not out) (str/includes? src sym)))
   :num-tests 100})
