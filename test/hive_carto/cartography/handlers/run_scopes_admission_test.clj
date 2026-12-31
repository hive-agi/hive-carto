;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.run-scopes-admission-test
  "Contract for `run-scopes!` heap-pressure admission control (the 51-scope
   fan-out that OOM'd). Policy (user-chosen): BLOCK until heap recovers, but
   never hang — on timeout proceed best-effort; never silently drop a scope.

   All deps are public vars, redef'd to drive the gate deterministically:
   mem-guard/check (pressure level), carto-config watermark/wait accessors,
   scan/mark-throttled! (throttle-status spy), run-scope! (execution spy)."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.handlers.core :as hc]
            [hive-cache.mem-guard :as mg]
            [hive-carto.cartography.config :as cfg]
            [hive-carto.cartography.scan :as scan]))

(deftest admission-all-ok-runs-every-scope-in-order
  (testing ":ok at every gate → each scope runs, in order, zero throttling"
    (let [ran (atom []) throttled (atom 0)]
      (with-redefs [mg/check             (fn [_ _] {:level :ok :snapshot {} :heap-pct 10})
                    cfg/heap-watermarks  (fn [] mg/default-watermarks)
                    cfg/heap-wait-max-ms (fn [] 90000)
                    scan/mark-throttled! (fn [& _] (swap! throttled inc))
                    hc/run-scope!        (fn [pid & _opts] (swap! ran conj pid))]
        (hc/run-scopes! ["a" "b" "c"])
        (is (= ["a" "b" "c"] @ran))
        (is (zero? @throttled))))))

(deftest admission-blocks-then-proceeds-on-recovery
  (testing ":hard then :ok → throttles (visible status) then proceeds"
    (let [ran (atom []) throttled (atom 0) calls (atom 0)]
      (with-redefs [mg/check             (fn [_ _]
                                           (swap! calls inc)
                                           (if (= 1 @calls)
                                             {:level :hard :snapshot {} :heap-pct 95}
                                             {:level :ok   :snapshot {} :heap-pct 40}))
                    cfg/heap-watermarks  (fn [] mg/default-watermarks)
                    cfg/heap-wait-max-ms (fn [] 90000)
                    scan/mark-throttled! (fn [& _] (swap! throttled inc))
                    hc/run-scope!        (fn [pid & _opts] (swap! ran conj pid))]
        (hc/run-scopes! ["x"])
        (is (= ["x"] @ran))           ; proceeded once heap recovered
        (is (pos? @throttled))))))    ; surfaced a throttled wait first

(deftest admission-timeout-proceeds-best-effort-never-drops
  (testing "sustained :hard past wait-max → proceeds best-effort, scope not dropped"
    (let [ran (atom []) throttled (atom 0)]
      (with-redefs [mg/check             (fn [_ _] {:level :hard :snapshot {} :heap-pct 99})
                    cfg/heap-watermarks  (fn [] mg/default-watermarks)
                    cfg/heap-wait-max-ms (fn [] 200)   ; tiny → fast timeout
                    scan/mark-throttled! (fn [& _] (swap! throttled inc))
                    hc/run-scope!        (fn [pid & _opts] (swap! ran conj pid))]
        (hc/run-scopes! ["y"])
        (is (= ["y"] @ran))           ; best-effort proceed — never hangs, never drops
        (is (pos? @throttled))))))    ; throttled at least once before timing out
