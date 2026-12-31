;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.suggest.solver-trifecta-test
  "Schema-derived facets for the U5.1 partition solver, driven by its own
   `m/=>` contracts (read back through `contract-io`, never a test-local copy).

   Generators come from the contracts' schemas. `Qn` and `ClusterLabel` carry
   `:gen/elements` pools in the source so generated edges and assignments
   share vertices; without that every relation below would hold vacuously.

   `solver_test` keeps the hand-written example tests; this namespace adds the
   property, mutation and golden facets plus the contract-coverage gate."
  (:require [clojure.test :refer [deftest is]]
            [hive-schemas.coverage :refer [deftest-contract-coverage]]
            [hive-schemas.test :as hst]
            [hive-carto.artisan.carto.suggest.solver :as s]
            [hive-carto.test-support.contract-io :as cio]))

;; =============================================================================
;; Graph derivatives
;; =============================================================================

;; THEOREM: invert-assignment partitions the qns by label: every qn sits in the
;; bucket of its own label, and the buckets together hold exactly the qns.
(hst/deftrifecta-from-schema invert-assignment-partitions-by-label
  s/invert-assignment
  {:in  (cio/in #'s/invert-assignment)
   :out (cio/out #'s/invert-assignment)
   :rel (fn [[a] out]
          (and (every? (fn [[qn lbl]] (contains? (get out lbl) qn)) a)
               (= (count a) (reduce + (map count (vals out))))
               (= (set (vals a)) (set (keys out)))))
   :golden-path "test/golden/carto/solver-invert-assignment.edn"
   :n-cases 6
   :num-tests 200})

;; THEOREM: cross-edges keeps exactly the edges whose two endpoints are both
;; assigned and sit in different clusters, in input order.
(hst/deftrifecta-from-schema cross-edges-are-the-inter-cluster-edges
  s/cross-edges
  {:in  (cio/in #'s/cross-edges)
   :out (cio/out #'s/cross-edges)
   :rel (fn [[edges a] out]
          (= (vec out)
             (filterv (fn [[u v]]
                        (and (contains? a u) (contains? a v)
                             (not= (get a u) (get a v))))
                      edges)))
   :num-tests 200})

;; THEOREM: a cluster's public surface is exactly the callees reached from
;; another cluster, filed under the callee's own label.
(hst/deftrifecta-from-schema public-surface-is-the-cross-edge-callees
  s/cluster-public-surface
  {:in  (cio/in #'s/cluster-public-surface)
   :out (cio/out #'s/cluster-public-surface)
   :rel (fn [[edges a] out]
          (let [xs (s/cross-edges edges a)]
            (and (= (set (map second xs)) (into #{} cat (vals out)))
                 (every? (fn [[lbl qns]] (every? #(= lbl (get a %)) qns)) out))))
   :num-tests 200})

;; THEOREM: cluster-coupling files every cross edge under its CALLER's label.
(hst/deftrifecta-from-schema coupling-files-cross-edges-by-caller
  s/cluster-coupling
  {:in  (cio/in #'s/cluster-coupling)
   :out (cio/out #'s/cluster-coupling)
   :rel (fn [[edges a] out]
          (and (= (set (s/cross-edges edges a)) (into #{} cat (vals out)))
               (every? (fn [[lbl es]] (every? #(= lbl (get a (first %))) es)) out)))
   :num-tests 200})

;; =============================================================================
;; Per-violation scorers
;; =============================================================================

;; THEOREM: the size-band penalty is zero inside [lo, hi] and the distance to
;; the nearer bound outside it.
(hst/deftrifecta-from-schema size-band-penalty-is-distance-to-band
  s/size-band-penalty-one
  {:in  (cio/in #'s/size-band-penalty-one)
   :out (cio/out #'s/size-band-penalty-one)
   :rel (fn [[n lo hi] out]
          (cond (< n lo) (= out (- lo n))
                (> n hi) (= out (- n hi))
                :else    (zero? out)))
   :golden-path "test/golden/carto/solver-size-band-penalty.edn"
   :n-cases 8
   :num-tests 300})

;; THEOREM: a strata violation is one edge running from a lower layer to a
;; higher one; unstratified endpoints never count.
(hst/deftrifecta-from-schema strata-violations-count-upward-edges
  s/count-strata-violations
  {:in  (cio/in #'s/count-strata-violations)
   :out (cio/out #'s/count-strata-violations)
   :rel (fn [[edges strata] out]
          (= out (count (filter (fn [[u v]]
                                  (let [lu (get strata u) lv (get strata v)]
                                    (and lu lv (< lu lv))))
                                edges))))
   :num-tests 200})

;; THEOREM: a keystone move is a pinned qn that is assigned, but not to its pin.
(hst/deftrifecta-from-schema keystone-moves-count-displaced-pins
  s/count-keystone-moves
  {:in  (cio/in #'s/count-keystone-moves)
   :out (cio/out #'s/count-keystone-moves)
   :rel (fn [[a pinned-of] out]
          (= out (count (filter (fn [[qn target]]
                                  (and (contains? a qn) (not= target (get a qn))))
                                pinned-of))))
   :num-tests 200})

;; =============================================================================
;; Energy + search
;; =============================================================================

;; THEOREM: energy is the weighted sum of the breakdown, under the caller's
;; weights when given and the defaults otherwise.
(hst/deftrifecta-from-schema energy-is-the-weighted-breakdown
  s/energy
  {:in  (cio/in #'s/energy)
   :out (cio/out #'s/energy)
   :rel (fn [[g a opts] out]
          (let [ws (or (:weights opts) s/default-weights)]
            (== out (reduce-kv (fn [t k v] (+ t (* (double (get ws k 0.0)) v)))
                               0.0
                               (s/breakdown g a opts)))))
   :num-tests 100})

;; THEOREM: solve answers a best assignment whose cluster map is its own
;; inversion, whose energy is its own score, and which never runs more
;; iterations than it was given.
(hst/deftrifecta-from-schema solve-answers-a-self-consistent-best
  s/solve
  ;; The contract's :iterations is any nat-int (the true domain); a property
  ;; run must not anneal for billions of steps, so THIS test's :in sizes it.
  ;; Every other knob is still drawn from the contract's own SolverOpts.
  {:in  [:cat s/Graph
         [:map
          [:iterations [:int {:min 0 :max 300}]]
          [:seed {:optional true} :int]
          [:trace? {:optional true} :boolean]
          [:max-coupling {:optional true} s/Knob]
          [:max-public {:optional true} s/Knob]
          [:size-lo {:optional true} s/Knob]
          [:size-hi {:optional true} s/Knob]
          [:pinned-of {:optional true} [:map-of s/Qn s/ClusterLabel]]
          [:strata {:optional true} [:map-of s/Qn :int]]
          [:effects-of {:optional true} [:map-of s/Qn s/EffectTags]]]]
   :out (cio/out #'s/solve)
   :rel (fn [[g opts] out]
          (let [opts' (merge-with (fn [x y] (if (map? x) (merge x y) y))
                                  s/default-opts opts)]
            (and (= (:clusters out) (s/invert-assignment (:assignment out)))
                 (== (:energy out) (s/energy g (:assignment out) opts'))
                 (<= (:iterations out) (:iterations opts'))
                 (= (some? (:history out)) (boolean (:trace? opts'))))))
   :num-tests 60})

;; THEOREM: every cluster solution->clusters keeps is a cluster of the
;; solution, inside the size band, and never the pinned-source bucket.
(hst/deftrifecta-from-schema clusters-are-banded-solution-clusters
  s/solution->clusters
  {:in  (cio/in #'s/solution->clusters)
   :out (cio/out #'s/solution->clusters)
   :rel (fn [[sol {:keys [min-size max-size pinned-source]
                   :or {min-size 1 max-size 10000}}] out]
          (let [kept (cond-> (:clusters sol) pinned-source (dissoc pinned-source))]
            (and (every? (set (vals kept)) out)
                 (every? #(<= min-size (count %) max-size) out)
                 (= (count out)
                    (count (filter #(<= min-size (count %) max-size) (vals kept)))))))
   :num-tests 200})

;; =============================================================================
;; propose-move: its Rng input carries no generator, so it is exercised here
;; directly. A seeded Random makes the proposal reproducible.
;; =============================================================================

(deftest propose-move-never-moves-a-pin-and-always-moves
  (let [a {"a" :p "b" :p "c" :q}]
    (dotimes [seed 50]
      (let [mv (s/propose-move (java.util.Random. seed) a #{"a"})]
        (is (not= "a" (:qn mv)) "a pinned qn is never proposed")
        (is (= (get a (:qn mv)) (:from mv)) ":from is the qn's current label")
        (is (not= (:from mv) (:to mv)) "a proposal always moves")))
    (is (nil? (s/propose-move (java.util.Random. 1) a #{"a" "b" "c"}))
        "nothing movable answers nil")))

;; =============================================================================
;; The gate
;; =============================================================================

(deftest-contract-coverage every-solver-fn-is-contracted
  {:paths  ["src/hive_carto/artisan/carto/suggest/solver.clj"]
   :exempt {}})
