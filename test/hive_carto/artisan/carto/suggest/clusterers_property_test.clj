;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.artisan.carto.suggest.clusterers-property-test
  "Property-based + baseline tests for the three concrete IGraphClusterer
   implementations registered under :connected-components, :ns-prefix, and
   :greedy-cohesion.

   Generates random qn dependency graphs and checks the universal
   invariants that EVERY clusterer must honor:

     1. Size bounds          — min-size <= count <= max-size
     2. Subset-of-nodes      — every qn in every cluster came from graph :nodes
     3. No empty clusters    — no #{} ever leaks out
     4. Determinism          — same input -> same output (set equality)

   Plus a baseline deftest suite with hand-rolled fixtures so regressions
   on trivial cases (triangle, empty graph, single node) are surfaced
   independently of the generator's coverage."
  (:require [clojure.set :as set]
            [clojure.string :as str]
            [clojure.test :refer [deftest testing is]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-carto.artisan.carto.suggest.protocols :as p]
            hive-carto.artisan.carto.suggest.clusterers.connected
            hive-carto.artisan.carto.suggest.clusterers.ns-prefix
            hive-carto.artisan.carto.suggest.clusterers.greedy))

;; =============================================================================
;; Generators
;; =============================================================================

(def gen-qn
  "Generator for a qualified-name string of the shape `ns.part/fn-part`.

   Constructs ns-parts as 2-3 tokens of 3 repeated alpha chars joined by
   `.`, and a fn-name as 1-3 tokens of 4 repeated alpha chars joined by
   `-`. The repeated-char token recipe intentionally yields a small
   alphabet so ns-prefix collisions (the crux of the :ns-prefix
   clusterer) are statistically likely inside a single graph."
  (gen/fmap (fn [[ns-parts fn-parts]]
              (str (clojure.string/join "." ns-parts) "/" (clojure.string/join "-" fn-parts)))
            (gen/tuple
              (gen/vector (gen/fmap #(apply str (take 3 (repeat %))) gen/char-alpha) 2 3)
              (gen/vector (gen/fmap #(apply str (take 4 (repeat %))) gen/char-alpha) 1 3))))

(def gen-graph
  "Generator for a qn dependency graph.

   Produces {:nodes #{qn} :edges #{[qn qn]}} with 3-20 nodes and 0-30
   edges. Edges are drawn from the node set so we never generate
   dangling references to unknown nodes (the clusterer implementations
   don't require this, but pinning it down keeps the invariants tight)."
  (gen/let [nodes (gen/set gen-qn {:min-elements 3 :max-elements 20})
            edges (gen/fmap set
                    (gen/vector (gen/tuple (gen/elements (vec nodes)) (gen/elements (vec nodes))) 0 30))]
    {:nodes nodes :edges edges}))

(def gen-size-opts
  "Generator for {:min-size m :max-size n} with 1 <= m <= n <= 20."
  (gen/let [lo (gen/choose 1 5)
            hi (gen/choose lo 20)]
    {:min-size lo :max-size hi}))

;; =============================================================================
;; Helpers
;; =============================================================================

(def ^:private algorithm-keys
  "Dispatch values for every concrete clusterer under test."
  [:connected-components :ns-prefix :greedy-cohesion])

(defn- make-clusterer [k]
  (p/make-clusterer {:type k}))

(defn- run-cluster [k graph opts]
  (p/cluster (make-clusterer k) graph opts))

(defn- cluster-size-ok? [lo hi c]
  (<= lo (count c) hi))

(defn- all-nodes-subset? [clusters all-nodes]
  (set/subset? (reduce into #{} clusters) all-nodes))

(defn- no-empty? [clusters]
  (every? seq clusters))

;; =============================================================================
;; Property: size bounds
;; =============================================================================

(defspec connected-respects-size-bounds 50
  (prop/for-all [graph gen-graph
                 opts  gen-size-opts]
    (let [{:keys [min-size max-size]} opts
          clusters (run-cluster :connected-components graph opts)]
      (every? (partial cluster-size-ok? min-size max-size) clusters))))

(defspec ns-prefix-respects-size-bounds 50
  (prop/for-all [graph gen-graph
                 opts  gen-size-opts]
    (let [{:keys [min-size max-size]} opts
          clusters (run-cluster :ns-prefix graph opts)]
      (every? (partial cluster-size-ok? min-size max-size) clusters))))

(defspec greedy-respects-size-bounds 50
  (prop/for-all [graph gen-graph
                 opts  gen-size-opts]
    (let [{:keys [min-size max-size]} opts
          clusters (run-cluster :greedy-cohesion graph opts)]
      (every? (partial cluster-size-ok? min-size max-size) clusters))))

;; =============================================================================
;; Property: subset-of-nodes
;; =============================================================================

(defspec connected-cluster-subset-of-nodes 50
  (prop/for-all [graph gen-graph
                 opts  gen-size-opts]
    (all-nodes-subset? (run-cluster :connected-components graph opts)
                       (:nodes graph))))

(defspec ns-prefix-cluster-subset-of-nodes 50
  (prop/for-all [graph gen-graph
                 opts  gen-size-opts]
    (all-nodes-subset? (run-cluster :ns-prefix graph opts)
                       (:nodes graph))))

(defspec greedy-cluster-subset-of-nodes 50
  (prop/for-all [graph gen-graph
                 opts  gen-size-opts]
    (all-nodes-subset? (run-cluster :greedy-cohesion graph opts)
                       (:nodes graph))))

;; =============================================================================
;; Property: no empty clusters
;; =============================================================================

(defspec connected-no-empty-cluster 50
  (prop/for-all [graph gen-graph
                 opts  gen-size-opts]
    (no-empty? (run-cluster :connected-components graph opts))))

(defspec ns-prefix-no-empty-cluster 50
  (prop/for-all [graph gen-graph
                 opts  gen-size-opts]
    (no-empty? (run-cluster :ns-prefix graph opts))))

(defspec greedy-no-empty-cluster 50
  (prop/for-all [graph gen-graph
                 opts  gen-size-opts]
    (no-empty? (run-cluster :greedy-cohesion graph opts))))

;; =============================================================================
;; Property: determinism — run twice, same answer
;;
;; We compare clusters as a *set of clusters* (ignoring seq order) because
;; the protocol contract says "best-first order not required". All three
;; impls happen to be deterministic in emission order too, but we don't
;; want to over-specify the contract.
;; =============================================================================

(defn- clusters-as-set [clusters]
  (set (map set clusters)))

(defspec connected-is-deterministic 50
  (prop/for-all [graph gen-graph
                 opts  gen-size-opts]
    (= (clusters-as-set (run-cluster :connected-components graph opts))
       (clusters-as-set (run-cluster :connected-components graph opts)))))

(defspec ns-prefix-is-deterministic 50
  (prop/for-all [graph gen-graph
                 opts  gen-size-opts]
    (= (clusters-as-set (run-cluster :ns-prefix graph opts))
       (clusters-as-set (run-cluster :ns-prefix graph opts)))))

(defspec greedy-is-deterministic 50
  (prop/for-all [graph gen-graph
                 opts  gen-size-opts]
    (= (clusters-as-set (run-cluster :greedy-cohesion graph opts))
       (clusters-as-set (run-cluster :greedy-cohesion graph opts)))))

;; =============================================================================
;; Baseline deftests — hand-rolled regression fixtures
;; =============================================================================

(def ^:private triangle-graph
  "Three mutually-connected qns with an identical ns-prefix (`aaa-`) so
   all three clusterers should collapse them into the same 3-clique."
  {:nodes #{"x.y/aaa-one" "x.y/aaa-two" "x.y/aaa-three"}
   :edges #{["x.y/aaa-one" "x.y/aaa-two"]
            ["x.y/aaa-two" "x.y/aaa-three"]
            ["x.y/aaa-one" "x.y/aaa-three"]}})

(deftest triangle-all-clusterers-return-the-whole-clique
  (testing "triangle graph with min-size=3 max-size=3 yields one 3-cluster"
    (doseq [k algorithm-keys]
      (testing (str "algorithm=" k)
        (let [clusters (run-cluster k triangle-graph {:min-size 3 :max-size 3})]
          (is (= 1 (count clusters))
              (str k " should return exactly one cluster on the triangle"))
          (is (= #{#{"x.y/aaa-one" "x.y/aaa-two" "x.y/aaa-three"}}
                 (clusters-as-set clusters))
              (str k " should return the full triangle as a single cluster")))))))

(deftest empty-graph-all-clusterers-return-empty-seq
  (testing "empty graph yields zero clusters across all algorithms"
    (doseq [k algorithm-keys]
      (testing (str "algorithm=" k)
        (let [clusters (run-cluster k {:nodes #{} :edges #{}}
                                    {:min-size 1 :max-size 10})]
          (is (some? clusters) (str k " must not return nil"))
          (is (empty? clusters) (str k " must return an empty seq")))))))

(deftest single-node-graph-connected-keeps-singleton
  (testing "connected-components keeps a single-node graph as one singleton"
    (let [graph {:nodes #{"x.y/aaa-one"} :edges #{}}
          clusters (run-cluster :connected-components graph
                                {:min-size 1 :max-size 10})]
      (is (= [#{"x.y/aaa-one"}] (vec clusters))))))

(deftest single-node-graph-ns-prefix-keeps-or-prunes
  (testing "ns-prefix with min-size=1 on a single node keeps the singleton"
    (let [graph {:nodes #{"x.y/aaa-one"} :edges #{}}
          clusters (run-cluster :ns-prefix graph
                                {:min-size 1 :max-size 10})]
      ;; Per the impl docstring, single-token groups may be kept —
      ;; the prefix "aaa" is non-blank so it survives the blank-first filter.
      (is (= [#{"x.y/aaa-one"}] (vec clusters))))))

(deftest single-node-graph-greedy-keeps-singleton
  (testing "greedy with min-size=1 on a single node keeps the singleton"
    (let [graph {:nodes #{"x.y/aaa-one"} :edges #{}}
          clusters (run-cluster :greedy-cohesion graph
                                {:min-size 1 :max-size 10})]
      (is (= [#{"x.y/aaa-one"}] (vec clusters))))))

;; =============================================================================
;; Disconnected edge case — the discriminating test for :connected-components
;; =============================================================================

(def ^:private disconnected-graph
  "Two isolated 3-node components: #{a b c} and #{x y z}.
   Each component is a triangle; no edges cross between them."
  {:nodes #{"a.a/aaa-a" "a.a/aaa-b" "a.a/aaa-c"
            "x.x/xxx-a" "x.x/xxx-b" "x.x/xxx-c"}
   :edges #{["a.a/aaa-a" "a.a/aaa-b"]
            ["a.a/aaa-b" "a.a/aaa-c"]
            ["a.a/aaa-a" "a.a/aaa-c"]
            ["x.x/xxx-a" "x.x/xxx-b"]
            ["x.x/xxx-b" "x.x/xxx-c"]
            ["x.x/xxx-a" "x.x/xxx-c"]}})

(deftest disconnected-components-connected-returns-exactly-two
  (testing "connected-components returns exactly 2 clusters on disjoint triangles"
    (let [clusters (run-cluster :connected-components disconnected-graph
                                {:min-size 3 :max-size 10})]
      (is (= 2 (count clusters))
          "connected-components must report both isolated triangles")
      (is (= #{#{"a.a/aaa-a" "a.a/aaa-b" "a.a/aaa-c"}
               #{"x.x/xxx-a" "x.x/xxx-b" "x.x/xxx-c"}}
             (clusters-as-set clusters))
          "the two clusters must be the two triangles exactly"))))

;; =============================================================================
;; Sanity: every algorithm keyword is resolvable
;; =============================================================================

(deftest every-algorithm-registered
  (testing "make-clusterer dispatches for every baseline algorithm"
    (doseq [k algorithm-keys]
      (is (some? (make-clusterer k))
          (str "make-clusterer must resolve " k)))))
