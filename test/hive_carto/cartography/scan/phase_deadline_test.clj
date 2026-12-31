;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.phase-deadline-test
  "CARTO-SCAN-STARTING-WEDGE: a claimed scan that never leaves phase `starting`
   fails with the phase name and the elapsed time instead of sitting there with
   no progress and no reason. Fakes only: injected deps, no scan, no index."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.handlers.scan-run :as scan-run]
            [hive-carto.cartography.scan :as scan]))

(deftest phase-overdue-is-pure-and-bounded-to-configured-phases
  (let [dl {:starting 1000}]
    (is (nil? (scan-run/phase-overdue {:phase :starting :phase-started-at 0} 1000 dl)) "at the deadline is not over it")
    (is (= {:phase :starting :elapsed-ms 1500 :deadline-ms 1000}
           (scan-run/phase-overdue {:phase :starting :phase-started-at 0} 1500 dl)))
    (is (nil? (scan-run/phase-overdue {:phase :collect :phase-started-at 0} 10000000 dl))
        "later phases are not bounded")
    (is (nil? (scan-run/phase-overdue {:phase :starting :phase-started-at 0} 5000 {:starting 0}))
        "a non-positive deadline switches the bound off")
    (is (nil? (scan-run/phase-overdue nil 5000 dl)))))

(deftest a-scan-stuck-in-starting-fails-with-phase-and-elapsed
  (let [pid     (str "wedge-" (random-uuid))
        release (promise)
        _       (scan/mark-started! pid)
        e       (try (scan-run/run-under-phase-deadline!
                      {:progress-fn scan/progress :deadlines {:starting 150} :poll-ms 20}
                      pid
                      (fn [] @release :never))
                     nil
                     (catch clojure.lang.ExceptionInfo e e))]
    (is (some? e))
    (is (= :carto/scan-phase-deadline (:tag (ex-data e))))
    (is (= :starting (:phase (ex-data e))))
    (is (> (:elapsed-ms (ex-data e)) 150))
    (is (re-find #"phase :starting for \d+ ms" (ex-message e)) (ex-message e))
    (is (re-find (re-pattern pid) (ex-message e)))))

(deftest a-scan-that-leaves-starting-in_time-is-not-cut
  (let [pid (str "ok-" (random-uuid))
        _   (scan/mark-started! pid)]
    (testing "its value comes back"
      (is (= :done (scan-run/run-under-phase-deadline!
                    {:progress-fn scan/progress :deadlines {:starting 100} :poll-ms 10}
                    pid
                    (fn [] (scan/mark-started! pid) (Thread/sleep 30) :done)))))
    (testing "a thunk that moves past `starting` is never overdue however long it runs"
      (is (= :slow (scan-run/run-under-phase-deadline!
                    {:progress-fn (constantly {:phase :collect :phase-started-at 0})
                     :deadlines {:starting 50} :poll-ms 10}
                    pid
                    (fn [] (Thread/sleep 200) :slow)))))
    (testing "a throw inside the thunk is rethrown as itself"
      (let [e (try (scan-run/run-under-phase-deadline!
                    {:progress-fn scan/progress :deadlines {:starting 5000} :poll-ms 10}
                    pid (fn [] (throw (ex-info "boom" {:x 1}))))
                   nil (catch clojure.lang.ExceptionInfo e e))]
        (is (= "boom" (ex-message e)))))))

(deftest run-scope-finalizes-a-wedged-scan-as-an-error-with-the-reason
  (let [pid       (str "wedge-run-" (random-uuid))
        finalized (atom nil)
        release   (promise)]
    (with-redefs [scan-run/phase-deadlines-ms (fn [] {:starting 150})
                  scan/scan-project! (fn [_] @release)]
      (scan-run/run-scope!* {:scan-running?   (constantly true)
                             :seed-running!   (fn [_] nil)
                             :finalize-scope! (fn [p m] (reset! finalized [p m]) m)}
                            pid nil))
    (deliver release :late)
    (let [[p m] @finalized]
      (is (= pid p))
      (is (re-find #"wedged in phase :starting for \d+ ms" (str (:error m))) (pr-str m)))))
