;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.heap-pressure-test
  (:require [clojure.test :refer [deftest is]]
            [hive-carto.cartography.scan.heap-pressure :as hp]))

(deftest normal-and-soft-pressure-never-request-collection
  (doseq [level [:ok :soft]]
    (let [calls (atom []) wm {:hard 0.92}
          result {:level level :snapshot {:wall-ms 1}}]
      (is (= result (hp/check :previous wm
                             (fn [prev limits] (swap! calls conj [prev limits]) result)
                             #(swap! calls conj :gc))))
      (is (= [[:previous wm]] @calls)))))

(deftest garbage-is-reclaimed-once-before-a-hard-abort
  (doseq [confirmed [:ok :soft :hard]]
    (let [calls (atom []) samples (atom [{:level :hard} {:level confirmed}])
          wm {:soft 0.80 :hard 0.92 :gc-overhead-frac 0.50}
          sample (fn [prev limits]
                   (swap! calls conj [prev limits])
                   (let [r (first @samples)] (swap! samples subvec 1) r))]
      (is (= {:level confirmed}
             (hp/check :previous wm sample #(swap! calls conj :gc))))
      (is (= [[:previous wm] :gc [nil wm]] @calls)
          "same watermarks, exactly one collection, fresh overhead window")
      (is (empty? @samples)))))

(deftest sustained-gc-thrashing-is-not-retried
  (let [reclaims (atom 0)
        result {:level :hard :gc-overhead 0.60 :heap-pct 85}]
    (is (= result (hp/check nil {:gc-overhead-frac 0.50}
                           (fn [& _] result) #(swap! reclaims inc))))
    (is (zero? @reclaims))))
