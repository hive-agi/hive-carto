;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.candidate.mallify.workload-test
  "Port coverage: exercise! dispatches through IWorkload (stub record), and
   ExplicitWorkload rides infer/with-recording over real pure fixture fns —
   no live store, no vendor, vars restored on every path."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.candidate.mallify.workload :as sut]
            [hive-dsl.result :as r]))

(defn fx-plus
  "Pure fixture subject."
  [a b]
  (+ a b))

(defn fx-word
  "Pure fixture subject."
  [s]
  (str s "!"))

(defrecord StubWorkload [seen]
  sut/IWorkload
  (-exercise! [_ vars]
    (reset! seen (mapv str vars))
    (r/ok {"stub/answer" [{:args [1] :ret 1}]})))

(deftest exercise!-dispatches-through-the-port
  (testing "a conforming impl is invoked with the vars"
    (let [seen (atom nil)
          res  (sut/exercise! (->StubWorkload seen) [#'fx-plus])]
      (is (r/ok? res))
      (is (= {"stub/answer" [{:args [1] :ret 1}]} (:ok res)))
      (is (= ["#'hive-carto.candidate.mallify.workload-test/fx-plus"] @seen))))
  (testing "a non-workload is a typed refusal, not a reflection error"
    (let [res (sut/exercise! 42 [#'fx-plus])]
      (is (r/err? res))
      (is (= :mallify/not-a-workload (:error res))))))

(deftest explicit-workload-records-real-calls
  (testing "the thunk's calls land per qn with args and returns"
    (let [wl  (sut/explicit-workload (fn [] (fx-plus 1 2) (fx-plus 3 4) (fx-word "hi")))
          res (sut/exercise! wl [#'fx-plus #'fx-word])]
      (is (r/ok? res))
      (let [calls (:ok res)]
        (is (= [{:args [1 2] :ret 3} {:args [3 4] :ret 7}]
               (get calls "hive-carto.candidate.mallify.workload-test/fx-plus")))
        (is (= [{:args ["hi"] :ret "hi!"}]
               (get calls "hive-carto.candidate.mallify.workload-test/fx-word"))))))
  (testing "vars are restored after the run"
    (let [wl (sut/explicit-workload (fn [] (fx-plus 1 1)))]
      (sut/exercise! wl [#'fx-plus])
      (is (= 5 (fx-plus 2 3)))
      (is (fn? @#'fx-plus))))
  (testing "a throwing thunk is a typed err and still restores"
    (let [wl  (sut/explicit-workload (fn [] (fx-plus 1 1) (throw (ex-info "boom" {}))))
          res (sut/exercise! wl [#'fx-plus])]
      (is (r/err? res))
      (is (= :infer/workload-threw (:error res)))
      (is (= 4 (fx-plus 2 2))))))
