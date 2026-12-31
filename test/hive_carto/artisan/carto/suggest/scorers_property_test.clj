;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.suggest.scorers-property-test
  "Property-based tests for the two baseline IClusterScorer implementations
   (`:coupling-ratio` and `:modularity`).

   Checks the core algebraic invariants documented on each scorer:

     :coupling-ratio
       - :cohesion ∈ [0, 1], :coupling = 1 - :cohesion
       - all-internal graph  → :cohesion = 1.0
       - all-external graph  → :cohesion = 0.0
       - empty-edge graph    → :cohesion = 0.0, :coupling = 1.0
       - :size = (count cluster)

     :modularity
       - :cohesion ∈ [0, 1], :coupling = 1 - :cohesion
       - trivial single-cluster-all-edges-inside partition → Q ≈ 0
       - two disjoint perfect components as two clusters   → Q > 0
       - empty-edge graph    → Q = 0.0, :cohesion = 0.0, :coupling = 1.0
       - :size = (count cluster)

   The two concrete scorer namespaces are loaded for side-effect so their
   `defmethod p/make-scorer` registrations are live under this test run —
   otherwise `p/make-scorer` dispatch blows up with
   IllegalArgumentException."
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-carto.artisan.carto.suggest.protocols :as p]
            hive-carto.artisan.carto.suggest.scorers.coupling
            hive-carto.artisan.carto.suggest.scorers.modularity))

;; =============================================================================
;; Generators — cluster / graph shapes
;; =============================================================================

(def gen-node
  "Small node universe so cluster/non-cluster overlap happens with
   non-trivial probability. Using keywords keeps sets hashable and
   shrinker output readable."
  (gen/elements [:a :b :c :d :e :f :g :h]))

(def gen-edge
  "Undirected edge represented as an ordered pair. The scorers treat
   endpoints symmetrically, so `[:a :b]` and `[:b :a]` are equivalent."
  (gen/tuple gen-node gen-node))

(def gen-graph
  "A graph with 0..12 edges drawn from the small node universe. :nodes
   is derived from the edges so property tests don't need to reason
   about disconnected singletons — the scorers only read :edges."
  (gen/let [edges (gen/vector gen-edge 0 12)]
    (let [edge-set (set edges)
          nodes    (into #{} cat edge-set)]
      {:nodes nodes
       :edges edge-set})))

(def gen-cluster
  "Non-empty cluster drawn from the node universe."
  (gen/fmap set (gen/not-empty (gen/vector-distinct gen-node {:max-elements 8}))))

(def gen-cluster-and-graph
  "Pair a cluster with a graph. Generating them independently is deliberate:
   we want a realistic mix of internal, external, and wholly-outside edges."
  (gen/tuple gen-cluster gen-graph))

;; =============================================================================
;; Helpers
;; =============================================================================

(defn- coupling-scorer [] (p/make-scorer {:type :coupling-ratio}))
(defn- modularity-scorer [] (p/make-scorer {:type :modularity}))

(defn- internal-count
  "Count edges with BOTH endpoints inside cluster."
  [cluster edges]
  (count (filter (fn [[a b]] (and (cluster a) (cluster b))) edges)))

(defn- external-count
  "Count edges with EXACTLY ONE endpoint inside cluster."
  [cluster edges]
  (count (filter (fn [[a b]]
                   (or (and (cluster a) (not (cluster b)))
                       (and (not (cluster a)) (cluster b))))
                 edges)))

(defn- in-unit-interval? [x]
  (and (number? x) (<= 0.0 (double x) 1.0)))

;; =============================================================================
;; :coupling-ratio — invariants
;; =============================================================================

(defspec coupling-cohesion-in-unit-interval 100
  (prop/for-all [[cluster graph] gen-cluster-and-graph]
    (let [{:keys [cohesion coupling]} (p/score (coupling-scorer) cluster graph)]
      (and (in-unit-interval? cohesion)
           (in-unit-interval? coupling)))))

(defspec coupling-complement-law 100
  (prop/for-all [[cluster graph] gen-cluster-and-graph]
    (let [{:keys [cohesion coupling]} (p/score (coupling-scorer) cluster graph)]
      ;; Tolerance to dodge IEEE-754 noise around the (- 1.0 x) subtraction.
      (< (Math/abs (- 1.0 (+ cohesion coupling))) 1.0e-9))))

(defspec coupling-size-is-cluster-count 100
  (prop/for-all [[cluster graph] gen-cluster-and-graph]
    (= (count cluster)
       (:size (p/score (coupling-scorer) cluster graph)))))

(defspec coupling-all-internal-gives-cohesion-1 50
  (prop/for-all [cluster gen-cluster
                 extra   (gen/vector gen-edge 1 10)]
    ;; Synthesize an all-internal graph by keeping only edges whose
    ;; endpoints both fall inside the cluster. If shrinking leaves zero
    ;; internal edges we fall back to a single self-contained edge so
    ;; the total is never zero.
    (let [internal-edges (->> extra
                              (filter (fn [[a b]] (and (cluster a) (cluster b))))
                              set)
          node           (first cluster)
          edges          (if (seq internal-edges)
                           internal-edges
                           #{[node node]})
          graph          {:nodes cluster :edges edges}
          {:keys [cohesion coupling]} (p/score (coupling-scorer) cluster graph)]
      (and (= 1.0 cohesion) (= 0.0 coupling)))))

(defspec coupling-all-external-gives-cohesion-0 50
  (prop/for-all [cluster gen-cluster]
    ;; Build cross-boundary edges by pairing each cluster member with a
    ;; fresh external node. Guarantees a strictly all-external graph.
    (let [external   :__outside__
          edges      (set (for [n cluster] [n external]))
          graph      {:nodes (conj cluster external) :edges edges}
          {:keys [cohesion coupling]} (p/score (coupling-scorer) cluster graph)]
      (and (= 0.0 cohesion) (= 1.0 coupling)))))

(deftest coupling-baseline-hand-rolled
  (testing "empty cluster, empty graph → cohesion 0, coupling 1, size 0"
    (let [m (p/score (coupling-scorer) #{} {:nodes #{} :edges #{}})]
      (is (= 0.0 (:cohesion m)))
      (is (= 1.0 (:coupling m)))
      (is (= 0   (:size m)))))

  (testing "triangle all-internal → cohesion 1.0"
    (let [cluster #{:a :b :c}
          graph   {:nodes cluster :edges #{[:a :b] [:b :c] [:c :a]}}
          m       (p/score (coupling-scorer) cluster graph)]
      (is (= 1.0 (:cohesion m)))
      (is (= 0.0 (:coupling m)))
      (is (= 3   (:size m)))))

  (testing "bridge graph → 1 internal, 1 external → cohesion 0.5"
    (let [cluster #{:a :b}
          graph   {:nodes #{:a :b :c} :edges #{[:a :b] [:b :c]}}
          m       (p/score (coupling-scorer) cluster graph)]
      (is (= 0.5 (:cohesion m)))
      (is (= 0.5 (:coupling m)))
      (is (= 2   (:size m))))))

(deftest coupling-empty-edge-graph-non-empty-cluster
  (testing "non-empty cluster with zero edges → cohesion 0, coupling 1"
    (let [cluster #{:a :b :c}
          graph   {:nodes cluster :edges #{}}
          m       (p/score (coupling-scorer) cluster graph)]
      (is (= 0.0 (:cohesion m)))
      (is (= 1.0 (:coupling m)))
      (is (= 3   (:size m))))))

;; =============================================================================
;; :modularity — invariants
;; =============================================================================

(defspec modularity-cohesion-in-unit-interval 100
  (prop/for-all [[cluster graph] gen-cluster-and-graph]
    (let [{:keys [cohesion coupling]} (p/score (modularity-scorer) cluster graph)]
      (and (in-unit-interval? cohesion)
           (in-unit-interval? coupling)))))

(defspec modularity-complement-law 100
  (prop/for-all [[cluster graph] gen-cluster-and-graph]
    (let [{:keys [cohesion coupling]} (p/score (modularity-scorer) cluster graph)]
      (< (Math/abs (- 1.0 (+ cohesion coupling))) 1.0e-9))))

(defspec modularity-size-is-cluster-count 100
  (prop/for-all [[cluster graph] gen-cluster-and-graph]
    (= (count cluster)
       (:size (p/score (modularity-scorer) cluster graph)))))

(defspec modularity-emits-q 50
  (prop/for-all [[cluster graph] gen-cluster-and-graph]
    ;; Regardless of shape the scorer must report a numeric :modularity key.
    (number? (:modularity (p/score (modularity-scorer) cluster graph)))))

(deftest modularity-trivial-whole-graph-is-zero
  (testing "all nodes in one cluster, all edges inside → Q = 0"
    ;; With a single cluster containing every endpoint, L_c = m and
    ;; d_c = 2m, so Q = (m/m) - (2m/2m)^2 = 1 - 1 = 0.
    (let [cluster #{:a :b :c :d}
          graph   {:nodes cluster
                   :edges #{[:a :b] [:b :c] [:c :d] [:d :a]}}
          m       (p/score (modularity-scorer) cluster graph)]
      (is (< (Math/abs (:modularity m)) 1.0e-9)
          "Q for whole-graph partition collapses to zero"))))

(deftest modularity-two-components-positive
  (testing "two perfect components as two clusters → Q > 0 for each"
    ;; Triangle {:a :b :c} disjoint from triangle {:d :e :f}.
    ;; Scoring either component alone should give strictly positive Q.
    (let [graph    {:nodes #{:a :b :c :d :e :f}
                    :edges #{[:a :b] [:b :c] [:c :a]
                             [:d :e] [:e :f] [:f :d]}}
          left     (p/score (modularity-scorer) #{:a :b :c} graph)
          right    (p/score (modularity-scorer) #{:d :e :f} graph)]
      (is (pos? (:modularity left))  "left component has positive Q")
      (is (pos? (:modularity right)) "right component has positive Q"))))

(deftest modularity-empty-edges-graph
  (testing "zero-edge graph → Q = 0, cohesion 0, coupling 1"
    (let [cluster #{:a :b}
          graph   {:nodes cluster :edges #{}}
          m       (p/score (modularity-scorer) cluster graph)]
      (is (= 0.0 (:modularity m)))
      (is (= 0.0 (:cohesion m)))
      (is (= 1.0 (:coupling m)))
      (is (= 2 (:size m))))))

;; =============================================================================
;; Cross-scorer parity — :size must be identical regardless of impl
;; =============================================================================

(defspec scorers-agree-on-size 50
  (prop/for-all [[cluster graph] gen-cluster-and-graph]
    (= (:size (p/score (coupling-scorer) cluster graph))
       (:size (p/score (modularity-scorer) cluster graph))
       (count cluster))))

;; =============================================================================
;; Sanity — the coupling scorer's own arithmetic matches our helper counters
;; =============================================================================

(defspec coupling-matches-hand-computed-ratio 50
  (prop/for-all [[cluster graph] gen-cluster-and-graph]
    (let [{:keys [edges]} graph
          internal (internal-count cluster edges)
          external (external-count cluster edges)
          total    (+ internal external)
          expected (if (zero? total) 0.0 (/ (double internal) total))
          {:keys [cohesion]} (p/score (coupling-scorer) cluster graph)]
      (< (Math/abs (- expected cohesion)) 1.0e-9))))
