;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.suggest.solver-test
  "Unit tests for the U5.1 MaxSAT-style namespace partition solver.

   Tests are split into:
     - Pure helpers (assignment derivatives, per-violation scorers)
     - Energy fn composition (breakdown + weighted sum)
     - SA loop convergence on synthetic graphs (deterministic via seed)
     - Cluster post-processing (size band + pinned-source dropout)

   The solver is intentionally pure — every test runs without touching
   the carto store or the KG."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.artisan.carto.suggest.solver :as s]))

;; =============================================================================
;; Fixtures
;; =============================================================================

;; Two clearly-separable cliques connected by a single bridge edge:
;;
;;   a -- b      e -- f
;;   |    |      |    |
;;   c -- d  --  g -- h
;;
;; Optimal partition: {a b c d} | {e f g h}, with a single cross-edge
;; (d → g). Any other partition has more cross-edges or a cycle.

(def two-clique-graph
  {:nodes #{"a" "b" "c" "d" "e" "f" "g" "h"}
   :edges #{["a" "b"] ["b" "c"] ["c" "d"] ["a" "d"]
           ["e" "f"] ["f" "g"] ["g" "h"] ["e" "h"]
           ["d" "g"]}})

(def cyclic-ns-graph
  "Two namespaces with mutual ns-cycle when partitioned as {a b}|{c d}."
  {:nodes #{"a" "b" "c" "d"}
   :edges #{["a" "c"] ["c" "a"]
           ["b" "d"] ["d" "b"]}})

;; =============================================================================
;; Pure helpers
;; =============================================================================

(deftest invert-assignment-roundtrip
  (let [a {"a" :p, "b" :p, "c" :q}]
    (is (= {:p #{"a" "b"} :q #{"c"}} (s/invert-assignment a)))))

(deftest cross-edges-skips-self-and-missing
  (let [a {"x" :p "y" :p "z" :q}]
    (is (= [["y" "z"]]
           (s/cross-edges [["x" "y"] ["y" "z"] ["q" "r"]] a)))))

(deftest cluster-coupling-counts-out-edges-per-label
  (let [a    {"a" :p "b" :p "c" :q "d" :q}
        e    #{["a" "c"] ["b" "d"] ["c" "a"]}
        coup (s/cluster-coupling e a)]
    (is (= 2 (count (get coup :p))))
    (is (= 1 (count (get coup :q))))))

(deftest cluster-public-surface-attributes-callee-cluster
  ;; a→c means callee c (in :q) is publicly consumed from :p
  (let [a {"a" :p "c" :q}
        e #{["a" "c"]}]
    (is (= {:q #{"c"}} (s/cluster-public-surface e a)))))

(deftest induced-ns-adjacency-drops-self-loops
  (let [a {"a" :p "b" :p "c" :q}
        e #{["a" "b"] ["a" "c"] ["c" "a"]}
        w (s/induced-ns-adjacency e a)]
    (is (= 1 (get-in w [:p :q])))
    (is (= 1 (get-in w [:q :p])))
    ;; No :p → :p self-edge despite ["a" "b"] both ∈ :p.
    (is (nil? (get-in w [:p :p])))
    (is (nil? (get-in w [:q :q])))))

;; =============================================================================
;; Per-violation scorers
;; =============================================================================

(deftest count-cycles-detects-mutual-recursion
  (let [a {"a" :p "b" :p "c" :q "d" :q}]
    (is (= 1 (s/count-cycles (:edges cyclic-ns-graph) a)))))

(deftest count-cycles-zero-for-acyclic-partition
  (let [a {"a" :p "b" :p "c" :q "d" :q}
        e #{["a" "c"] ["b" "d"]}]   ; only :p → :q, no back-edge
    (is (zero? (s/count-cycles e a)))))

(deftest count-coupling-violations-respects-threshold
  (let [a {"x1" :p "x2" :p "x3" :p
           "y1" :q "y2" :q}
        e #{["x1" "y1"] ["x2" "y1"] ["x3" "y2"] ["x1" "y2"]}]
    ;; :p has 4 cross-edges. With max-coupling=2 → overage 2.
    ;; :q has 0 out-edges.
    (is (= 2 (s/count-coupling-violations e a 2)))
    (is (zero? (s/count-coupling-violations e a 4)))))

(deftest count-public-violations-uses-distinct-callees
  (let [a {"x" :p "y" :q "z" :q}
        e #{["x" "y"] ["x" "z"]}]
    ;; :q surfaces 2 public callees (y, z). max-public=1 → overage 1.
    (is (= 1 (s/count-public-violations e a 1)))
    (is (zero? (s/count-public-violations e a 2)))))

(deftest size-band-penalty-handles-low-and-high
  (is (= 5 (s/size-band-penalty-one 5  10 20)))   ; 5 below lo
  (is (= 0 (s/size-band-penalty-one 15 10 20)))   ; in band
  (is (= 5 (s/size-band-penalty-one 25 10 20)))   ; 5 above hi
  (is (= 0 (s/size-band-penalty-one 10 10 20)))   ; lo boundary inclusive
  (is (= 0 (s/size-band-penalty-one 20 10 20)))) ; hi boundary inclusive

(deftest count-size-violations-uses-loc-when-provided
  (let [a {"a" :p "b" :p "c" :q}
        opts {:size-lo 10 :size-hi 50
              :loc-of {"a" 100 "b" 100 "c" 5}}]
    ;; :p loc=200 → over by 150. :q loc=5 → under by 5. total = 155.
    (is (= 155 (s/count-size-violations a opts)))))

(deftest count-strata-violations-only-back-edges
  (let [strata {"hi" 2 "mid" 1 "lo" 0}
        ;; hi → lo OK (down). lo → hi VIOLATION. unstratified ignored.
        edges  #{["hi" "lo"] ["lo" "hi"] ["x" "y"]}]
    (is (= 1 (s/count-strata-violations edges strata)))))

(deftest count-keystone-moves-counts-displaced-pins
  (let [a {"k1" :stay "k2" :moved "n" :other}
        pinned-of {"k1" :stay "k2" :stay "k3" :stay}]
    ;; k2 is at :moved instead of :stay → 1. k3 not in assignment → 0.
    (is (= 1 (s/count-keystone-moves a pinned-of)))))

(deftest count-purity-mixing-charges-distinct-tags
  (let [a {"a" :p "b" :p "c" :q}
        eff {"a" #{:io} "b" #{:state} "c" #{:io}}]
    ;; :p has {:io :state} → 1 mix point. :q has {:io} → 0.
    (is (= 1 (s/count-purity-mixing a eff))))
  (testing "untagged qns contribute nothing"
    (is (zero? (s/count-purity-mixing {"a" :p} {})))))

;; =============================================================================
;; Energy fn composition
;; =============================================================================

(deftest energy-clean-partition-on-two-cliques-is-low
  (let [opt-asg {"a" :L "b" :L "c" :L "d" :L
                 "e" :R "f" :R "g" :R "h" :R}
        bad-asg {"a" :L "b" :L "c" :R "d" :R
                 "e" :L "f" :L "g" :R "h" :R}
        opts    {:max-coupling 1 :max-public 1
                 :size-lo 1 :size-hi 100
                 :weights s/default-weights}]
    (is (< (s/energy two-clique-graph opt-asg opts)
           (s/energy two-clique-graph bad-asg opts)))))

(deftest breakdown-shape-stable
  (let [b (s/breakdown two-clique-graph
                       (zipmap (:nodes two-clique-graph) (repeat :one))
                       (merge s/default-opts {}))]
    (is (every? b [:cycle :unresolved :coupling :public :size :strata
                   :keystone :purity]))))

;; =============================================================================
;; SA loop
;; =============================================================================

(deftest solve-returns-feasible-shape
  (let [sol (s/solve two-clique-graph
                     {:iterations 200 :seed 7
                      :weights {:cycle 1000 :coupling 5 :public 3
                                :size 0 :strata 0 :keystone 0 :purity 0
                                :unresolved 0}})]
    (is (map? (:assignment sol)))
    (is (= (:nodes two-clique-graph) (set (keys (:assignment sol)))))
    (is (number? (:energy sol)))
    (is (map? (:clusters sol)))))

(deftest solve-is-deterministic-under-seed
  (let [opts {:iterations 300 :seed 42
              :weights {:cycle 1000 :coupling 5 :public 3
                        :size 0 :strata 0 :keystone 0 :purity 0
                        :unresolved 0}}
        s1 (s/solve two-clique-graph opts)
        s2 (s/solve two-clique-graph opts)]
    (is (= (:assignment s1) (:assignment s2)))
    (is (= (:energy s1) (:energy s2)))))

(deftest solve-respects-pinned-keystones
  (let [opts {:iterations 500 :seed 11
              :pinned-of {"a" :KEEP-A "h" :KEEP-H}}
        sol  (s/solve two-clique-graph opts)]
    (is (= :KEEP-A (get-in sol [:assignment "a"])))
    (is (= :KEEP-H (get-in sol [:assignment "h"])))))

(deftest solve-improves-or-keeps-energy
  (let [opts {:iterations 800 :seed 3
              :weights {:cycle 1000 :coupling 5 :public 3
                        :size 0 :strata 0 :keystone 0 :purity 0
                        :unresolved 0}}
        ;; Initial = singleton-per-node has high coupling+public penalties
        ;; on the dense two-clique graph; solver should reduce that.
        a0    (s/initial-assignment two-clique-graph {})
        e0    (s/energy two-clique-graph a0 (merge s/default-opts opts))
        sol   (s/solve two-clique-graph opts)]
    (is (<= (:energy sol) e0))))

(deftest solve-trace-history-only-when-requested
  (let [no-trace (s/solve two-clique-graph {:iterations 50 :seed 1})
        trace    (s/solve two-clique-graph {:iterations 50 :seed 1
                                            :trace? true})]
    (is (nil? (:history no-trace)))
    (is (sequential? (:history trace)))
    (is (= 50 (count (:history trace))))))

(deftest solve-terminates-when-everything-pinned
  (let [pinned (zipmap (:nodes two-clique-graph) (repeat :forever))
        sol    (s/solve two-clique-graph {:iterations 1000
                                          :seed 99
                                          :pinned-of pinned})]
    (is (every? #(= :forever %) (vals (:assignment sol))))))

;; =============================================================================
;; Cluster post-processing
;; =============================================================================

(deftest solution->clusters-applies-size-band
  (let [sol {:clusters {:big   #{"a" "b" "c" "d"}
                        :small #{"x"}
                        :mid   #{"p" "q"}}}
        out (s/solution->clusters sol {:min-size 2 :max-size 3})]
    (is (= 1 (count out)))
    (is (= #{"p" "q"} (first out)))))

(deftest solution->clusters-drops-pinned-source-bucket
  (let [sol {:clusters {:keep-here   #{"x" "y" "z"}
                        :extracted-1 #{"a" "b"}
                        :extracted-2 #{"c" "d" "e"}}}
        out (s/solution->clusters sol {:pinned-source :keep-here
                                       :min-size 2
                                       :max-size 100})]
    (is (= 2 (count out)))
    (is (every? #(not (contains? % "x")) out))))
