;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.detectors.all-test
  "Sanity check: requiring the detector hub registers >= 11 detectors.

   Pure registry assertion — no MCP calls, no carto store reads."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.detectors.all]
            [hive-carto.cartography.detectors.core :as core]))

(deftest hub-loads-all-bundled-detectors
  (testing "requiring detectors.all forces registration of every sibling"
    (let [registered (core/list-detectors)]
      (is (>= (count registered) 11)
          (str "Expected >= 11 detectors after loading detectors.all, got "
               (count registered) ": "
               (mapv :key registered))))))
