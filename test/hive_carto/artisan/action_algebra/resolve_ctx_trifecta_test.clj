;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.resolve-ctx-trifecta-test
  "Schema-derived facet for `resolve-ctx`. Its contract generates requests
   against a scope no index holds, so every territory read misses and the
   ctx must DEGRADE to :ctx/missing rather than fabricate facts."
  (:require [hive-schemas.test :as hst]
            [hive-carto.artisan.action-algebra.resolve-ctx :as rc]
            [hive-carto.test-support.contract-io :as cio]
            [clojure.set]))

;; THEOREM: resolved and missing facts are disjoint, related memories are
;; always missing, and a caller-supplied body is carried under :proposed.
(hst/deftrifecta-from-schema resolve-ctx-surfaces-absence
  rc/resolve-ctx
  {:in  (cio/in #'rc/resolve-ctx)
   :out (cio/out #'rc/resolve-ctx)
   :rel (fn [[req] out]
          (and (empty? (clojure.set/intersection (:ctx/resolved out) (:ctx/missing out)))
               (contains? (:ctx/missing out) :related-memories)
               (= (:pure-core-tier out) (or (:pure-core-tier req) 0))
               (or (nil? (:proposed req))
                   (not= :action/make-pure (:verb req))
                   (= (:proposed req) (get-in out [:proposed (:qn req)])))))
   :num-tests 30
   :n-cases 4})
