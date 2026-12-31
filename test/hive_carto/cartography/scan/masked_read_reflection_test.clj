;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.masked-read-reflection-test
  "The masked-read path (universe/resident-rows -> discovery/scope-files ->
   worktree/under?) compiles with no reflective interop. A reflective
   `.startsWith` on an untyped Path cost 17% of masked-read CPU in
   NoSuchMethodException stack fills (bench ledger 20261023210111-5cef5deb,
   iter2 H1). Reloads each ns under *warn-on-reflection* and captures *err*."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]))

(def masked-read-nses
  '[hive-carto.cartography.scan.discovery
    hive-carto.cartography.scan.universe
    hive-carto.cartography.scan.tags
    hive-carto.cartography.worktree])

(defn- reflection-warnings [ns-sym]
  (let [w (java.io.StringWriter.)]
    (binding [*warn-on-reflection* true
              *err* w]
      (require ns-sym :reload))
    (filterv #(str/includes? % "Reflection warning")
             (str/split-lines (str w)))))

(deftest masked-read-path-has-no-reflection
  (doseq [n masked-read-nses]
    (testing (str n)
      (is (= [] (reflection-warnings n))))))
