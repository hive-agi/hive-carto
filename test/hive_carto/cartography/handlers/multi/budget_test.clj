;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.multi.budget-test
  "Per-op budgets inside one `multi`: no op may outlive the batch's own
   bound, so a slow op yields a failed row and the rows before it survive."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-carto.cartography.handlers.multi.budget :as budget]))

(deftest an-op-is-clamped-to-what-the-batch-has-left
  (is (= 5000 (budget/op-budget-ms {:requested-ms 120000 :remaining-ms 7000 :margin-ms 2000})))
  (is (= 3000 (budget/op-budget-ms {:requested-ms 3000 :remaining-ms 100000 :margin-ms 2000}))))

(deftest an-unbounded-batch-leaves-the-op-its-own-budget
  (is (= 3000 (budget/op-budget-ms {:requested-ms 3000 :remaining-ms nil :margin-ms 2000})))
  (is (nil? (budget/op-budget-ms {:requested-ms nil :remaining-ms nil :margin-ms 2000}))))

(deftest an-unbounded-op-in-a-bounded-batch-is-bounded
  (is (= 8000 (budget/op-budget-ms {:requested-ms nil :remaining-ms 10000 :margin-ms 2000}))))

(deftest an-exhausted-batch-skips-the-op
  (is (= :exhausted (budget/op-budget-ms {:requested-ms 120000 :remaining-ms 2000 :margin-ms 2000})))
  (is (= :exhausted (budget/op-budget-ms {:requested-ms 120000 :remaining-ms -5 :margin-ms 2000})))
  (is (= 500 (budget/op-budget-ms {:requested-ms 120000 :remaining-ms 2500 :margin-ms 2000}))
      "any positive remainder is still a budget"))

(deftest budgeted-dispatch-runs-ops-with-their-budget-and-skips-past-the-deadline
  (let [clock (atom 0)
        seen  (atom [])
        d     (budget/budgeted-dispatch
               {:dispatch       (fn [p] (swap! seen conj (:timeout-ms p))
                                  (swap! clock + 6000)
                                  {:type "text" :text "{}"})
                :now-ms         #(deref clock)
                :deadline-ms    14000
                :margin-ms      2000
                :requested-ms   (fn [p] (:timeout-ms p 120000))
                :exhausted      (fn [p] {:skipped (:command p)})})]
    (d {:command "a"})
    (d {:command "b"})
    (is (= {:skipped "c"} (d {:command "c"})))
    (is (= [12000 6000] @seen) "each op got what the batch had left")))
