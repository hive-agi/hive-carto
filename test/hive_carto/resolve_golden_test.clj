;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.resolve-golden-test
  "Golden over `try-resolve`, the late-binding leaf: it resolves a present
   var, and answers nil (never throws) for an absent namespace, an absent
   var in a present namespace, and an unqualified symbol."
  (:require [hive-test.golden :refer [deftest-golden]]
            [hive-carto.resolve :as lazy]))

(deftest-golden try-resolve-never-throws
  "test/golden/hive-carto/try-resolve.edn"
  {:present        (str (lazy/try-resolve 'clojure.core/inc))
   :absent-ns      (lazy/try-resolve 'covg.no.such.ns/f)
   :absent-var     (lazy/try-resolve 'clojure.core/covg-no-such-var)
   :unqualified    (lazy/try-resolve 'inc)})
