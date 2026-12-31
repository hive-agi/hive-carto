;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.suggest.clusterers.constraint-test
  "Adapter tests for the IGraphClusterer wrapper around the U5.1 solver.

   These tests exercise:
     1. defmethod registration (make-clusterer :constraint-solver)
     2. cfg → solver opts merging
     3. cluster-call output shape compliance with the protocol contract"
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.artisan.carto.suggest.protocols :as p]
            ;; side-effect require: registers the defmethod
            hive-carto.artisan.carto.suggest.clusterers.constraint))

;; Force a deterministic seed for every adapter call in this ns.
(def base-cfg
  {:type       :constraint-solver
   :iterations 200
   :seed       17
   :weights    {:cycle 1000 :coupling 5 :public 3
                :size 0 :strata 0 :keystone 0 :purity 0
                :unresolved 0}})

(def small-graph
  {:nodes #{"a" "b" "c" "d"}
   :edges #{["a" "b"] ["c" "d"]}})

(deftest make-clusterer-resolves-constraint-solver
  (let [impl (p/make-clusterer base-cfg)]
    (is (some? impl))
    (is (satisfies? p/IGraphClusterer impl))))

(deftest cluster-call-returns-seq-of-sets
  (let [impl   (p/make-clusterer base-cfg)
        result (p/cluster impl small-graph {:min-size 1 :max-size 100})]
    (is (sequential? result))
    (is (every? set? result))
    (is (every? string? (mapcat identity result)))))

(deftest cluster-respects-size-band
  (let [impl   (p/make-clusterer base-cfg)
        result (p/cluster impl small-graph {:min-size 2 :max-size 10})]
    (is (every? #(<= 2 (count %) 10) result))))

(deftest cluster-honors-pinned-source-dropout
  (let [pinned-cfg (assoc base-cfg
                          :pinned-of    {"a" :SOURCE "b" :SOURCE "c" :SOURCE}
                          :pinned-source :SOURCE)
        impl       (p/make-clusterer pinned-cfg)
        result     (p/cluster impl small-graph
                              {:min-size 1 :max-size 100})]
    ;; Source bucket is dropped → "a"/"b"/"c" should not appear in any
    ;; emitted cluster (they are pinned to :SOURCE, which is the
    ;; stay-bucket).
    (is (every? (fn [s] (not-any? #{"a" "b" "c"} s)) result))))

(deftest cluster-honors-keystone-pin
  (let [pinned-cfg (assoc base-cfg
                          :pinned-of {"a" :PIN}
                          :iterations 500)
        impl       (p/make-clusterer pinned-cfg)
        ;; Even though we don't drop the :PIN bucket, the keystone "a"
        ;; must remain pinned regardless of the SA temperature.
        result     (p/cluster impl small-graph
                              {:min-size 1 :max-size 100})]
    (testing "Pinned qn appears in exactly one emitted cluster"
      (is (= 1 (count (filter #(contains? % "a") result)))))))
