;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.coalesce-test
  "Card [CARTO-SCALE-T4b] 20260914120925-6dd2b815: one index run per scope at a
   time, a burst costs at most two runs, and nobody is answered by a run that
   started before they asked."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-carto.cartography.coalesce :as co]))

(defn- k [] (keyword (str "k" (random-uuid))))

(deftest a-lone-request-runs
  (let [key (k)]
    (is (= {:result 1 :coalesced? false} (co/run-coalesced! key (constantly 1))))
    (testing "a request after the run finished runs again: nothing is cached"
      (is (= {:result 2 :coalesced? false} (co/run-coalesced! key (constantly 2)))))))

(deftest a-burst-costs-at-most-two-runs
  (let [key     (k)
        runs    (atom 0)
        gate    (promise)
        f       (fn [] (let [n (swap! runs inc)] (when (= 1 n) @gate) n))
        leader  (future (co/run-coalesced! key f))
        _       (Thread/sleep 50)
        waiters (doall (repeatedly 10 #(future (co/run-coalesced! key f))))]
    (Thread/sleep 100)
    (deliver gate true)
    ;; Realize every waiter BEFORE reading the run count: a lazy deref left
    ;; the second run still in flight when @runs was checked.
    (let [answers (mapv deref waiters)]
      (is (= 1 (:result @leader)))
      (is (= 2 @runs) "the leader's run, then ONE run for everyone who waited")
      (is (every? #(= 2 (:result %)) answers)
          "every waiter is answered by the run that started after it arrived")
      (is (= 9 (count (filter :coalesced? answers)))))))

(deftest no-one-reuses-a-run-that-started-before-they-asked
  (let [key    (k)
        gate   (promise)
        first  (future (co/run-coalesced! key (fn [] @gate :stale)))
        _      (Thread/sleep 50)
        second (future (co/run-coalesced! key (constantly :fresh)))]
    (Thread/sleep 50)
    (deliver gate true)
    (is (= :stale (:result @first)))
    (is (= {:result :fresh :coalesced? false} @second))))

(deftest reuse-false-always-runs
  (let [key  (k)
        runs (atom 0)
        gate (promise)
        a    (future (co/run-coalesced! key (fn [] @gate (swap! runs inc))))
        _    (Thread/sleep 50)
        bs   (doall (repeatedly 3 #(future (co/run-coalesced! key {:reuse? false}
                                                               (fn [] (swap! runs inc))))))]
    (deliver gate true)
    (run! deref bs)
    @a
    (is (= 4 @runs))))

(deftest a-failed-run-is-never-reused
  (let [key (k)]
    (is (thrown? clojure.lang.ExceptionInfo
                 (co/run-coalesced! key #(throw (ex-info "boom" {})))))
    (is (= {:result :ok :coalesced? false} (co/run-coalesced! key (constantly :ok))))))

(deftest a-wait-past-the-budget-is-busy
  (let [key  (k)
        gate (promise)
        a    (future (co/run-coalesced! key (fn [] @gate :a)))]
    (Thread/sleep 50)
    (is (= :carto/busy
           (try (co/run-coalesced! key {:wait-ms 50} (constantly :b)) nil
                (catch clojure.lang.ExceptionInfo e (:tag (ex-data e))))))
    (deliver gate true)
    @a))
