;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.merge-apply-trifecta-test
  "Schema-derived facets for the PURE anchor resolution of `merge-apply`.
   The dry-run and merge verbs write disk and are exempt in the coverage
   gate. Generated ctx scopes name no indexed scope, so the KG read misses
   and the silent-zero guard is exercised."
  (:require [hive-schemas.test :as hst]
            [hive-carto.artisan.action-algebra.commit :as commit]
            [hive-carto.artisan.action-algebra.merge-apply :as ma]
            [hive-carto.test-support.contract-io :as cio]))

;; THEOREM: the anchors hold every touched qn, with no duplicates.
(hst/deftrifecta-from-schema merge-anchors-cover-the-touched-qns
  ma/merge-anchor-qns
  {:in  (cio/in #'ma/merge-anchor-qns)
   :out (cio/out #'ma/merge-anchor-qns)
   :rel (fn [[p _] out]
          (and (every? (set out) (commit/touched-qns p))
               (= (count out) (count (distinct out)))))
   :num-tests 100})

;; THEOREM: without a scope the resolution is the ctx anchor set, resolved;
;; with a scope, a touched qn the KG lacks makes it unresolved.
(hst/deftrifecta-from-schema anchor-resolution-never-reads-a-miss-as-zero
  ma/anchor-resolution
  {:in  (cio/in #'ma/anchor-resolution)
   :out (cio/out #'ma/anchor-resolution)
   :rel (fn [[p ctx] out]
          (if (:scope ctx)
            (= (:resolved? out) (empty? (:unresolved out)))
            (and (:resolved? out) (= (:anchor-qns out) (ma/merge-anchor-qns p ctx)))))
   :num-tests 60
   :n-cases 4})
