;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.relocate.core.wave-test
  "Dependency stratification of the moved namespace set.

   An edge `from -> to` means `from` depends on `to`, so wave 0 is the set with
   no intra-set dependencies and a wave-N namespace depends only on waves below
   N — the wave index IS the safe relocation order.

   Cycles are REPORTED, never broken: `tiers-from-adjacency` silently collapses
   a cycle onto one shared tier, so `:cycles` must come from `find-cycles` and
   never be inferred from the tier map."
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [malli.core :as m]
            [hive-carto.relocate.core.schema :as schema]
            [hive-carto.relocate.core.wave :as wave]))

;; ============================================================================
;; Fixtures — pure adjacency, no IO
;; ============================================================================

(def ^:private chain      {"a" {"b" 1} "b" {"c" 1} "c" {}})
(def ^:private diamond    {"top" {"l" 1 "r" 1} "l" {"bot" 1} "r" {"bot" 1} "bot" {}})
(def ^:private disconnect {"a" {} "b" {} "c" {}})
(def ^:private self-loop  {"a" {"a" 1}})
(def ^:private two-cycle  {"a" {"b" 1} "b" {"a" 1}})

(defn- waves-of [adj] (:waves (wave/partition-waves adj)))

;; ============================================================================
;; Wave assignment
;; ============================================================================

(deftest wave-zero-is-the-dependency-free-set
  (testing "a namespace with no intra-set dependencies is wave 0"
    (is (= {} (waves-of {})))
    (is (= {"solo" 0} (waves-of {"solo" {}})))
    (is (= {"a" 0 "b" 0 "c" 0} (waves-of disconnect)))))

(deftest linear-chain-stratifies-by-depth
  (testing "a depends on b depends on c — c relocates first"
    (is (= {"a" 2 "b" 1 "c" 0} (waves-of chain)))))

(deftest diamond-stratifies-by-longest-path
  (testing "both middles sit above the shared sink, the apex above both"
    (is (= {"bot" 0 "l" 1 "r" 1 "top" 2} (waves-of diamond)))))

(deftest cycles-are-reported-not-broken
  (testing "a two-namespace cycle is reported"
    (let [{:keys [waves cycles]} (wave/partition-waves two-cycle)]
      (is (= [["a" "b"]] cycles))
      (is (= {"a" 0 "b" 0} waves)
          "the tier map silently collapses the cycle — which is exactly why
           :cycles may never be inferred from it")))

  (testing "a self-loop is reported"
    (let [{:keys [cycles]} (wave/partition-waves self-loop)]
      (is (= [["a"]] cycles))))

  (testing "an acyclic graph reports no cycles"
    (is (= [] (:cycles (wave/partition-waves chain))))
    (is (= [] (:cycles (wave/partition-waves diamond))))
    (is (= [] (:cycles (wave/partition-waves disconnect)))))

  (testing "a namespace that self-loops INSIDE a larger cycle is reported once"
    (let [{:keys [cycles]} (wave/partition-waves
                            {"a" {"b" 1 "a" 1} "b" {"a" 1} "s" {"s" 1} "t" {"a" 1} "u" {}})]
      (is (= [["s"] ["a" "b"]] cycles))
      (is (= 1 (count (filter #(= ["a" "b"] %) cycles)))))))

;; ============================================================================
;; Restriction — waves are over the MOVED set only
;; ============================================================================

(deftest extra-set-dependencies-are-ignored-for-layering
  (let [full  {"m.a" {"m.b" 1 "ext.x" 4} "m.b" {"ext.y" 2} "ext.x" {"m.a" 9} "m.c" {}}
        moved #{"m.a" "m.b" "m.c" "m.d"}
        restricted (wave/restrict-adjacency full moved)]

    (testing "only edges with BOTH endpoints in the moved set survive"
      (is (= {"m.a" {"m.b" 1} "m.b" {} "m.c" {} "m.d" {}} restricted)))

    (testing "a moved namespace absent from the graph still gets a wave"
      (is (contains? restricted "m.d"))
      (is (= 0 (get (waves-of restricted) "m.d"))))

    (testing "layering over the restricted graph mentions no external namespace"
      (is (= {"m.a" 1 "m.b" 0 "m.c" 0 "m.d" 0} (waves-of restricted))))

    (testing "layering the UNRESTRICTED graph leaks external namespaces and a
              spurious cycle — restriction is load-bearing, not cosmetic"
      (let [{:keys [waves cycles]} (wave/partition-waves full)]
        (is (contains? waves "ext.x"))
        (is (contains? waves "ext.y"))
        (is (seq cycles))))))

(deftest restriction-of-an-empty-set-is-empty
  (is (= {} (wave/restrict-adjacency {"a" {"b" 1}} #{}))))

;; ============================================================================
;; Determinism
;; ============================================================================

(deftest partition-waves-is-deterministic
  (testing "the same input yields byte-identical output across repeated calls"
    (let [big (assoc (into {} (for [i (range 40)] [(str "n" i) {(str "n" (inc i)) 1}]))
                     "n40" {})
          runs (repeatedly 20 #(wave/partition-waves big))]
      (is (= 1 (count (set runs))))
      (is (= {"n0" 40 "n20" 20 "n39" 1 "n40" 0}
             (select-keys (:waves (first runs)) ["n0" "n20" "n39" "n40"]))))))

;; ============================================================================
;; Properties
;; ============================================================================

(def ^:private gen-dag-adjacency
  "A random DAG over n0..n7: an edge only ever points to a HIGHER index, so the
   graph is acyclic by construction."
  (gen/let [n     (gen/choose 1 8)
            edges (gen/vector (gen/tuple (gen/choose 0 7) (gen/choose 0 7)) 0 20)]
    (let [nodes (mapv #(str "n" %) (range n))]
      (reduce (fn [acc [a b]]
                (let [[lo hi] [(min a b) (max a b)]]
                  (if (or (= lo hi) (>= hi n))
                    acc
                    (assoc-in acc [(str "n" lo) (str "n" hi)] 1))))
              (zipmap nodes (repeat {}))
              edges))))

(defspec wave-n-depends-only-on-lower-waves 300
  (prop/for-all [adj gen-dag-adjacency]
    (let [{:keys [waves cycles]} (wave/partition-waves adj)]
      (and (empty? cycles)
           (every? (fn [[from tos]]
                     (every? #(< (get waves %) (get waves from)) (keys tos)))
                   adj)))))

(defspec every-node-gets-exactly-one-wave 300
  (prop/for-all [adj gen-dag-adjacency]
    (let [{:keys [waves]} (wave/partition-waves adj)]
      (and (= (set (keys adj)) (set (keys waves)))
           (every? #(and (integer? %) (>= % 0)) (vals waves))))))

(defspec partition-waves-conforms-to-wave-result 200
  (prop/for-all [adj gen-dag-adjacency]
    (m/validate schema/WaveResult (wave/partition-waves adj))))

(defspec restriction-never-invents-a-namespace 300
  (prop/for-all [adj gen-dag-adjacency
                 keep-n (gen/choose 0 8)]
    (let [ns-set (set (take keep-n (sort (keys adj))))
          r      (wave/restrict-adjacency adj ns-set)]
      (and (= ns-set (set (keys r)))
           (every? #(every? ns-set (keys %)) (vals r))))))
