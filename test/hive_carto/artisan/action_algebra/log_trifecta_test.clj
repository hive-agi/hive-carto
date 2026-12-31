;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.log-trifecta-test
  "Schema-derived facets for the commit DAG traversals in `log`, driven by
   its `m/=>` contracts (`Commits` generates acyclic parent chains)."
  (:require [hive-schemas.test :as hst]
            [hive-carto.artisan.action-algebra.log :as alog]
            [hive-carto.test-support.contract-io :as cio]))

;; THEOREM: a path to root starts at the commit, follows parents, and ends at
;; a commit with no parent (or is empty for an unknown id).
(hst/deftrifecta-from-schema path-to-root-follows-parents
  alog/path-to-root
  {:in  (cio/in #'alog/path-to-root)
   :out (cio/out #'alog/path-to-root)
   :rel (fn [[_ id] out]
          (or (empty? out)
              (and (= id (:commit/id (first out)))
                   (every? (fn [[a b]] (= (:commit/parent-id a) (:commit/id b)))
                           (partition 2 1 out)))))
   :num-tests 100})

;; THEOREM: children-of answers exactly the commits naming the id as parent.
(hst/deftrifecta-from-schema children-of-names-the-parent
  alog/children-of
  {:in  (cio/in #'alog/children-of)
   :out (cio/out #'alog/children-of)
   :rel (fn [[_ id] out] (every? #(= id (:commit/parent-id %)) out))
   :num-tests 100})
