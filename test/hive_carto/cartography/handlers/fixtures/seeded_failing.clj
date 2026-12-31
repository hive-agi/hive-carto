;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
(ns hive-carto.cartography.handlers.fixtures.seeded-failing
  "Fixture for the run-one regression: one deliberately-failing + one passing
   test. Deliberately NOT a *-test ns, so the runner does not execute it
   standalone — run-one requires it explicitly."
  (:require [clojure.test :refer [deftest is]]))

(deftest seeded-fail (is (= 1 2) "deliberately fails"))
(deftest seeded-pass (is (= 3 3)))
