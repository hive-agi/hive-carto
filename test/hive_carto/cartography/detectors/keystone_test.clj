;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.detectors.keystone-test
  "Tests for the :keystone detector.

   Three layers of coverage:

     1. Registry roundtrip — loading the detector ns must register
        :keystone with a valid :run-fn under the core registry.

     2. Pure helpers — `min-max-normalize`, `composite-score`,
        `build-call-edges` — exercised on synthetic inputs without
        touching the carto-store.

     3. Pure aggregation (`rows->candidates`) — synthetic graphs with
        known keystone topology, asserts canonical row shape, drop-zero
        rule, DESC sort by confidence, and that the hub node ranks #1.

   No carto-store coupling: the impure helpers are reached only
   indirectly through the empty-scope run-fn smoke test."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-carto.cartography.detectors.core :as detectors]
            [hive-carto.cartography.detectors.keystone :as ks]))

;; =============================================================================
;; Registry roundtrip
;; =============================================================================

(deftest keystone-registers-itself
  (testing "loading keystone ns registers :keystone with the core registry"
    (let [entry (detectors/get-detector :keystone)]
      (is (some? entry) "registry must contain :keystone")
      (is (= "keystone" (:name entry)))
      (is (string? (:description entry)))
      (is (var? (:run-fn entry)))
      (is (fn? @(:run-fn entry))))))

(deftest keystone-listed
  (testing "list-detectors enumerates :keystone"
    (let [names (into #{} (map :name) (detectors/list-detectors))]
      (is (contains? names "keystone")))))

;; =============================================================================
;; Pure helpers
;; =============================================================================

(deftest min-max-normalize-empty
  (is (= {} (ks/min-max-normalize {}))))

(deftest min-max-normalize-constant
  (testing "constant scores collapse to 0.0 (no signal)"
    (is (= {:a 0.0 :b 0.0 :c 0.0}
           (ks/min-max-normalize {:a 5.0 :b 5.0 :c 5.0})))))

(deftest min-max-normalize-spread
  (testing "min maps to 0.0, max maps to 1.0, others linear"
    (let [out (ks/min-max-normalize {:a 0.0 :b 5.0 :c 10.0})]
      (is (== 0.0 (:a out)))
      (is (== 0.5 (:b out)))
      (is (== 1.0 (:c out))))))

(deftest composite-score-bounds
  (testing "weights sum to 1.0 → composite stays in [0,1] for inputs in [0,1]"
    (is (== 0.0 (ks/composite-score 0.0 0.0)))
    (is (== 1.0 (ks/composite-score 1.0 1.0)))
    (is (== 0.6 (ks/composite-score 1.0 0.0)))
    (is (== 0.4 (ks/composite-score 0.0 1.0)))))

(deftest composite-score-tolerates-nil
  (testing "nil components default to 0.0"
    (is (== 0.0 (ks/composite-score nil nil)))
    (is (== 0.6 (ks/composite-score 1.0 nil)))))

;; =============================================================================
;; rows->candidates — canonical shape + topology
;; =============================================================================

(defn- canonical-row?
  "True when `r` carries the five mandatory carto-detector keys + the
   three keystone-specific keys with the right value types."
  [r]
  (and (map? r)
       (string? (:qn r))
       (number? (:confidence r))
       (<= 0.0 (:confidence r) 1.0)
       (or (nil? (:file r))   (string? (:file r)))
       (or (nil? (:line r))   (integer? (:line r)))
       (string? (:reason r))
       (number? (:centrality-pagerank r))
       (number? (:centrality-betweenness r))
       (integer? (:reverse-impact-size r))))

(def ^:private hub-rows
  [{:qn "ns/A" :file "/a" :line 1}
   {:qn "ns/B" :file "/b" :line 1}    ;; hub
   {:qn "ns/C" :file "/c" :line 1}
   {:qn "ns/D" :file "/d" :line 1}
   {:qn "ns/E" :file "/e" :line 1}])

(def ^:private hub-edges
  [["ns/A" "ns/B"] ["ns/C" "ns/B"] ["ns/D" "ns/B"]
   ["ns/E" "ns/B"] ["ns/B" "ns/D"]])

(def ^:private hub-caller-counts
  {"ns/A" 0 "ns/B" 4 "ns/C" 0 "ns/D" 1 "ns/E" 0})

(deftest rows->candidates-empty-graph
  (testing "no rows + no edges → empty vec"
    (is (= [] (ks/rows->candidates [] [] {})))))

(deftest rows->candidates-canonical-shape
  (testing "every emitted row carries the canonical keys"
    (let [out (ks/rows->candidates hub-rows hub-edges hub-caller-counts)]
      (is (every? canonical-row? out)))))

(deftest rows->candidates-hub-ranks-first
  (testing "the hub node ranks #1 by composite score"
    (let [out (ks/rows->candidates hub-rows hub-edges hub-caller-counts)]
      (is (= "ns/B" (:qn (first out)))))))

(deftest rows->candidates-desc-sort
  (testing "results are sorted by :confidence DESC"
    (let [out   (ks/rows->candidates hub-rows hub-edges hub-caller-counts)
          confs (mapv :confidence out)]
      (is (= confs (vec (reverse (sort confs))))))))

(deftest rows->candidates-drops-zero-composite
  (testing "leaf nodes whose normalized composite is 0 are dropped"
    (let [out (ks/rows->candidates hub-rows hub-edges hub-caller-counts)]
      ;; 5 nodes, only the hub clears 0.0 → exactly 1 row in this 4-leaf
      ;; star graph (the spokes all share the lowest centrality).
      (is (= 1 (count out))))))

(deftest rows->candidates-chain-graph
  (testing "chain graph A→B→C→D→E (with extras into B) ranks middle nodes"
    (let [rows  (mapv (fn [n] {:qn (str "ns/" n) :file "/" :line 1})
                      ["A" "B" "C" "D" "E" "F" "G"])
          edges [["ns/A" "ns/B"] ["ns/B" "ns/C"] ["ns/C" "ns/D"]
                 ["ns/D" "ns/E"] ["ns/F" "ns/B"] ["ns/G" "ns/B"]]
          ccnt  (zipmap (map :qn rows) (repeat 0))
          out   (ks/rows->candidates rows edges ccnt)]
      (is (= "ns/B" (:qn (first out)))
          "B is the highest-degree hub, must rank first")
      (is (every? canonical-row? out)))))

(deftest rows->candidates-includes-impact-size
  (testing ":reverse-impact-size mirrors the caller-count input"
    (let [out (ks/rows->candidates hub-rows hub-edges hub-caller-counts)
          row (first (filter #(= "ns/B" (:qn %)) out))]
      (is (= 4 (:reverse-impact-size row))))))

;; =============================================================================
;; build-call-edges — exception-free contract
;; =============================================================================

(deftest build-call-edges-empty-scope
  (testing "empty rows produce empty edges"
    (is (= [] (ks/build-call-edges [] "noproject")))))

;; =============================================================================
;; run-fn — empty / blank scope smoke
;; =============================================================================

(deftest run-fn-returns-vector-on-empty-scope
  (testing "blank/nil scope yields empty vec rather than throwing"
    (is (= [] (ks/run-fn {})))
    (is (= [] (ks/run-fn {:scope nil})))
    (is (= [] (ks/run-fn {:scope "   "})))))
