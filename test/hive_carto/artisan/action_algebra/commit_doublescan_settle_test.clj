;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.commit-doublescan-settle-test
  "CARTO-PERF-COMMIT-DOUBLESCAN review: the 4-arity `oracle-refreshed-kg?`
   skips the commit's own re-projection only for an oracle rescan that ran
   under the projection locks and settles clean, the rule refresh-carto-kg!
   is judged by."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.artisan.action-algebra.commit :as commit]))

(def ^:private ok-bres {:ok {:isomorphic? true :rescan {:status :ok :files 1}}})
(def ^:private h1 {"/p/a.clj" "h1"})
(def ^:private h2 {"/p/a.clj" "h2"})

(deftest settled-clean-rescan-skips-refresh
  (is (true? (commit/oracle-refreshed-kg? ok-bres "s" h1 h1))))

(deftest superseded-bytes-do-not-skip
  (testing "a file that moved during the oracle leaves its rows describing old bytes"
    (is (false? (commit/oracle-refreshed-kg? ok-bres "s" h1 h2)))))

(deftest unlocked-oracle-does-not-skip
  (testing "nil hashes mean the oracle ran without the projection locks"
    (is (false? (commit/oracle-refreshed-kg? ok-bres "s" nil nil)))))

(deftest incomplete-scan-does-not-skip
  (is (false? (commit/oracle-refreshed-kg?
               {:ok {:rescan {:status :ok :needs-rescan true}}} "s" h1 h1)))
  (is (false? (commit/oracle-refreshed-kg?
               {:ok {:rescan {:status :ok :collect-errors ["boom"]}}} "s" h1 h1))))

(deftest scopeless-or-failed-does-not-skip
  (is (false? (commit/oracle-refreshed-kg? ok-bres nil h1 h1)))
  (is (false? (commit/oracle-refreshed-kg?
               {:error :iso/index-not-refreshed :rescan {:status :failed}} "s" h1 h1))))
