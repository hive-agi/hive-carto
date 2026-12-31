;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan-throttle-clock-test
  "Contract for `mark-throttled!`: the admission gate calls it every 250ms
   while heap is pressured. It must be idempotent across that poll loop —
   preserving `:phase-started-at` while already throttled so the derived
   `:phase-elapsed-ms` reflects the TOTAL throttle wait, and re-stamping a
   fresh clock only when transitioning INTO `:throttled` from another phase."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.scan :as scan]
            [hive-carto.cartography.scan.progress :as scan-progress]
            [hive-carto.cartography.scan.progress-view :as progress-view]))

(def ^:private progress-atom @#'scan-progress/scan-progress)

(deftest mark-throttled-preserves-clock-while-throttled
  (testing "re-stamping while already throttled keeps the original phase-started-at"
    (swap! progress-atom assoc "throttle-test"
           {:phase :throttled :phase-started-at 1000 :heap-pct 81})
    (scan/mark-throttled! "throttle-test" 88)
    (let [p (scan/progress "throttle-test")]
      (is (= :throttled (:phase p)))
      (is (= 1000 (:phase-started-at p))
          "clock preserved across a subsequent poll")
      (is (= 88 (:heap-pct p))
          "heap-pct still refreshed to the latest reading")))

  (testing "transition INTO throttled from another phase stamps a fresh clock"
    (swap! progress-atom assoc "throttle-test2"
           {:phase :collect :phase-started-at 1000})
    (scan/mark-throttled! "throttle-test2" 85)
    (let [p (scan/progress "throttle-test2")]
      (is (= :throttled (:phase p)))
      (is (not= 1000 (:phase-started-at p))
          "fresh clock when the prior phase was not :throttled")))

  (swap! progress-atom dissoc "throttle-test" "throttle-test2"))

(deftest mark-throttled-stamps-and-preserves-wait-max
  (testing "3-arity stamps the wait-max budget; a later 2-arity poll preserves it"
    (swap! progress-atom dissoc "throttle-wm")
    (scan/mark-throttled! "throttle-wm" 80 90000)
    (is (= 90000 (:throttle-wait-max-ms (scan/progress "throttle-wm"))))
    (scan/mark-throttled! "throttle-wm" 88)
    (is (= 90000 (:throttle-wait-max-ms (scan/progress "throttle-wm")))
        "wait-max budget preserved when a poll omits it")
    (swap! progress-atom dissoc "throttle-wm")))

(deftest derive-progress-view-surfaces-throttle-deadline
  (let [msg (fn [progress now]
              (:message (progress-view/derive-progress-view {:progress progress :now-ms now})))
        throttled {:phase :throttled :heap-pct 85 :phase-started-at 1000 :throttle-wait-max-ms 90000}]
    (testing "throttled message surfaces the auto-proceed remaining time"
      (is (re-find #"auto-proceeds in ~60s" (msg throttled 31000)))
      (is (re-find #"auto-proceeds in ~0s" (msg throttled 95000))
          "remaining clamps to 0 past the deadline"))
    (testing "remaining-ms is exposed as a derived field"
      (is (= 60000 (:throttle-remaining-ms
                    (progress-view/derive-progress-view {:progress throttled :now-ms 31000})))))
    (testing "no wait-max stamped (legacy) omits the auto-proceeds suffix"
      (is (not (re-find #"auto-proceeds"
                        (msg {:phase :throttled :heap-pct 85 :phase-started-at 1000} 31000)))))))
