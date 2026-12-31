;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.merge-trifecta-test
  "Schema-derived facets for `merge/plan-merge`, driven by its `m/=>`
   contract (`Commits` generates acyclic parent chains)."
  (:require [hive-schemas.test :as hst]
            [hive-carto.artisan.action-algebra.log :as alog]
            [hive-carto.artisan.action-algebra.merge :as amerge]
            [hive-carto.test-support.contract-io :as cio]))

;; THEOREM: an unknown tip is reported as such; a known pair either shares a
;; merge base (auto/conflict, naming that base) or has disjoint roots.
(hst/deftrifecta-from-schema plan-merge-reads-the-merge-base
  amerge/plan-merge
  {:in  (cio/in #'amerge/plan-merge)
   :out (cio/out #'amerge/plan-merge)
   :rel (fn [[cs a b] out]
          (let [ids (set (map :commit/id cs))]
            (case (:status out)
              :unknown-tip     (not (and (ids a) (ids b)))
              :disjoint-roots  (nil? (alog/merge-base cs a b))
              (:auto :conflict) (= (:base out) (alog/merge-base cs a b)))))
   :num-tests 100})
