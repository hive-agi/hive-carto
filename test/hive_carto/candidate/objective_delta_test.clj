;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.candidate.objective-delta-test
  "A move scored by its delta must agree EXACTLY with the from-scratch
   objective. The oracle is `objective/evaluate` itself, not a copy of its
   arithmetic, so a drift in either side fails here."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-carto.candidate.fixtures :as fixtures]
            [hive-carto.candidate.objective :as objective]
            [hive-carto.candidate.objective-delta :as delta]
            [hive-dsl.result :as r]))

(def world-ref (fixtures/sealed-world "a"))

(defn- from-scratch
  "Measured metric values of `assignment` per `objective/evaluate`."
  [graph assignment config]
  (let [res (objective/evaluate world-ref graph assignment
                                (assoc config :baseline-assignment assignment)
                                {})]
    (assert (r/ok? res) (pr-str res))
    (into {}
          (keep (fn [[k env]]
                  (when (= :measured (:metric/status env))
                    [k (:metric/value env)])))
          (:objective/vector (:ok res)))))

(def graph
  {:nodes #{"demo/a" "demo/b" "demo/c" "demo/d"}
   :edges #{["demo/a" "demo/b"]
            ["demo/b" "demo/a"]
            ["demo/b" "demo/c"]
            ["demo/c" "demo/d"]
            ["demo/d" "demo/d"]}})

(def config
  {:max-coupling 0
   :max-public 0
   :size-lo 1
   :size-hi 3
   :strata {"demo/a" 2 "demo/b" 2 "demo/c" 1 "demo/d" 0}
   :pinned-of {"demo/a" :one}
   :effects-of {"demo/a" #{:io} "demo/c" #{:state}}})

(def start {"demo/a" :one "demo/b" :one "demo/c" :one "demo/d" :one})

(deftest one-move-delta-matches-a-recount
  (let [state (:ok (delta/index graph start config))
        d     (:ok (delta/move-delta state "demo/c" :two))
        after (from-scratch graph (assoc start "demo/c" :two) config)
        before (from-scratch graph start config)]
    (testing "every locally updatable metric is reported"
      (is (= #{:cut-edge-count :coupling :api-surface :size :purity
               :keystone :architecture-direction}
             (set (keys (:delta/metrics d))))))
    (testing "each delta equals after - before"
      (doseq [[k v] (:delta/metrics d)]
        (is (== (- (get after k) (get before k)) v) (str k))))
    (testing "non-local metrics abstain instead of being approximated"
      (is (= #{:scc-count :transitive-reach :churn :ownership
               :contract-density/declared :contract-density/inferable}
             (set (keys (:delta/abstain d))))))))

(deftest moving-a-node-to-its-own-label-is-free
  (let [state (:ok (delta/index graph start config))]
    (is (every? zero? (vals (:delta/metrics
                             (:ok (delta/move-delta state "demo/a" :one))))))))

(deftest index-totals-equal-the-objective
  (let [state (:ok (delta/index graph start config))
        scratch (from-scratch graph start config)]
    (doseq [[k v] (delta/totals state)]
      (is (== (get scratch k) v) (str k)))))

(deftest invalid-input-is-refused
  (is (r/err? (delta/index {:nodes #{"x"} :edges #{}} {} config)))
  (let [state (:ok (delta/index graph start config))]
    (is (r/err? (delta/apply-move state "demo/zzz" :one)))
    (is (r/err? (delta/move-delta state "demo/zzz" :one)))
    (is (r/err? (delta/move-delta state "demo/a" nil)))))

(deftest index-is-the-only-pass-over-the-edge-set
  (testing "move-delta reads adjacency of the moved node only"
    (let [state (:ok (delta/index graph start config))]
      (is (not (contains? state :edges))))))

;; -----------------------------------------------------------------------------
;; Property: deltas composed along a path == from-scratch on the final layout
;; -----------------------------------------------------------------------------

(def ^:private gen-case
  (gen/let [n       (gen/choose 1 7)
            labels  (gen/return [:p :q :r :s])
            edges   (gen/vector (gen/tuple (gen/choose 0 (dec n))
                                           (gen/choose 0 (dec n)))
                                0 18)
            assign  (gen/vector (gen/elements labels) n)
            moves   (gen/vector (gen/tuple (gen/choose 0 (dec n))
                                           (gen/elements labels))
                                0 8)
            tags    (gen/vector (gen/set (gen/elements [:io :state :clock])
                                         {:max-elements 2})
                                n)
            locs    (gen/vector (gen/choose 0 9) n)
            use-loc gen/boolean
            maxc    (gen/choose 0 3)
            lo      (gen/choose 0 3)
            span    (gen/choose 0 4)]
    (let [qn     #(str "g/n" %)
          nodes  (into #{} (map qn) (range n))]
      {:graph      {:nodes nodes
                    :edges (into #{} (map (fn [[a b]] [(qn a) (qn b)])) edges)}
       :assignment (zipmap (map qn (range n)) assign)
       :moves      (mapv (fn [[i l]] [(qn i) l]) moves)
       :config     (cond-> {:max-coupling maxc
                            :max-public 0
                            :size-lo lo
                            :size-hi (+ lo span)
                            :pinned-of {(qn 0) :p}
                            :effects-of (zipmap (map qn (range n)) tags)}
                     use-loc (assoc :loc-of (zipmap (map qn (range n)) locs)))})))

(defspec composed-deltas-agree-exactly-with-a-recount 150
  (prop/for-all [{:keys [graph assignment moves config]} gen-case]
    (let [state0 (:ok (delta/index graph assignment config))
          [state sums]
          (reduce (fn [[s acc] [v l]]
                    (let [d (:ok (delta/move-delta s v l))]
                      [(:ok (delta/apply-move s v l))
                       (merge-with + acc (:delta/metrics d))]))
                  [state0 {}]
                  moves)
          final   (reduce (fn [a [v l]] (assoc a v l)) assignment moves)
          scratch (from-scratch graph final config)]
      (and (= final (delta/assignment state))
           (every? (fn [[k v]]
                     (== (get scratch k)
                         (+ (get (delta/totals state0) k) (get sums k 0))
                         v))
                   (delta/totals state))))))
