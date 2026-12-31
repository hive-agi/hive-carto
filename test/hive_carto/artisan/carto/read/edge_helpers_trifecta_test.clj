;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.artisan.carto.read.edge-helpers-trifecta-test
  "Trifecta for `surviving-neighbor-refs` — the pure filter core of the
   CARTO-PERF fix. `select-neighbors` now runs this pure step, then projects
   the survivors through `edge->row` in bounded-parallel (hive-weave). Locking
   the filter contract here means the parallelism refactor can never silently
   change WHICH neighbors survive (relation match + self-loop exclusion),
   only HOW FAST they are projected."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [clojure.test.check.clojure-test :refer [defspec]]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-carto.artisan.carto.read.edge-helpers :as eh]))

;; =============================================================================
;; Generators
;; =============================================================================

(def gen-node (gen/elements ["a" "b" "c" "d" "e"]))

(def gen-edge
  (gen/let [from gen-node
            rel  (gen/elements [:depends-on :implements])
            conf (gen/double* {:min 0.0 :max 1.0 :NaN? false :infinite? false})]
    {:kg-edge/from from :kg-edge/relation rel :kg-edge/confidence conf}))

(def gen-args
  "[edges opts] — :apply? arg-vector pinned to the depends-on / :kg-edge/from
   pipeline (the carto-callers shape)."
  (gen/let [edges  (gen/vector gen-edge 0 20)
            id-set (gen/set gen-node)]
    [edges {:relation :depends-on :neighbor-key :kg-edge/from :id-set id-set}]))

;; =============================================================================
;; Trifecta — golden + property + mutation
;; =============================================================================

(deftrifecta surviving-neighbor-refs
  hive-carto.artisan.carto.read.edge-helpers/surviving-neighbor-refs
  {:golden-path "test/golden/carto/edge-helpers-surviving-refs.edn"
   :apply?      true
   :cases
   {:mixed-relations
    [[{:kg-edge/from "a" :kg-edge/relation :depends-on  :kg-edge/confidence 0.9}
      {:kg-edge/from "b" :kg-edge/relation :implements  :kg-edge/confidence 0.5}
      {:kg-edge/from "c" :kg-edge/relation :depends-on  :kg-edge/confidence 0.8}]
     {:relation :depends-on :neighbor-key :kg-edge/from :id-set #{}}]
    :self-loop-dropped
    [[{:kg-edge/from "a"    :kg-edge/relation :depends-on :kg-edge/confidence 0.9}
      {:kg-edge/from "self" :kg-edge/relation :depends-on :kg-edge/confidence 1.0}]
     {:relation :depends-on :neighbor-key :kg-edge/from :id-set #{"self"}}]
    :empty
    [[] {:relation :depends-on :neighbor-key :kg-edge/from :id-set #{}}]}
   :gen       gen-args
   :pred      (fn [refs]
                (and (vector? refs)
                     (every? (fn [r] (and (vector? r) (= 2 (count r)))) refs)))
   :num-tests 200
   :mutations
   [["no-relation-filter"
     (fn [edges opts]
       (into [] (comp (remove #(contains? (:id-set opts) (get % (:neighbor-key opts))))
                      (map (fn [e] [(get e (:neighbor-key opts)) (:kg-edge/confidence e)])))
             edges))]
    ["no-selfloop-filter"
     (fn [edges opts]
       (into [] (comp (filter #(= (:relation opts) (:kg-edge/relation %)))
                      (map (fn [e] [(get e (:neighbor-key opts)) (:kg-edge/confidence e)])))
             edges))]
    ["drop-confidence"
     (fn [edges opts]
       (into [] (comp (filter #(= (:relation opts) (:kg-edge/relation %)))
                      (remove #(contains? (:id-set opts) (get % (:neighbor-key opts))))
                      (map (fn [e] [(get e (:neighbor-key opts)) nil])))
             edges))]]})

;; =============================================================================
;; Cross-input invariants (the :pred above only sees output shape)
;; =============================================================================

(defspec surviving-refs-honours-relation-and-selfloop 200
  (prop/for-all [[edges opts] gen-args]
    (let [refs   (eh/surviving-neighbor-refs edges opts)
          id-set (:id-set opts)
          survivors (filter (fn [e]
                              (and (= :depends-on (:kg-edge/relation e))
                                   (not (contains? id-set (:kg-edge/from e)))))
                            edges)]
      (and
       ;; never emits a self-loop neighbor
       (every? #(not (contains? id-set (first %))) refs)
       ;; never more refs than input edges
       (<= (count refs) (count edges))
       ;; exactly the depends-on, non-self edges survive, in order
       (= (mapv :kg-edge/from survivors)        (mapv first refs))
       ;; confidence preserved positionally
       (= (mapv :kg-edge/confidence survivors)  (mapv second refs))))))

(deftest select-neighbors-projects-the-surviving-refs
  (testing "bounded-parallel projection preserves order + count of the refs"
    (let [edges [{:kg-edge/from "a"    :kg-edge/relation :depends-on :kg-edge/confidence 0.9}
                 {:kg-edge/from "x"    :kg-edge/relation :implements :kg-edge/confidence 0.5}
                 {:kg-edge/from "b"    :kg-edge/relation :depends-on :kg-edge/confidence 0.8}
                 {:kg-edge/from "self" :kg-edge/relation :depends-on :kg-edge/confidence 1.0}]
          opts  {:relation :depends-on :neighbor-key :kg-edge/from :id-set #{"self"}
                 :edge->row-fn (fn [nid conf] {:qn nid :confidence conf})}
          refs  (eh/surviving-neighbor-refs edges opts)
          rows  (eh/select-neighbors edges opts)]
      (is (= [["a" 0.9] ["b" 0.8]] refs))
      (is (= (mapv first refs)  (mapv :qn rows)))
      (is (= (mapv second refs) (mapv :confidence rows))))))

;; =============================================================================
;; Edge dedup — a live clj-kondo edge (0.95) and a stored :depends-on edge
;; (0.85) for the same [from to relation] must yield ONE row, not two
;; (CARTO-EDGE-DEDUP): carto callers/callees/implements no longer double-count.
;; =============================================================================

(deftest select-neighbors-dedups-duplicate-edges
  (testing "two edges for the same [from to relation] collapse to one row, max confidence kept"
    (let [edges [{:kg-edge/from "callerA" :kg-edge/to "target" :kg-edge/relation :depends-on :kg-edge/confidence 0.95}
                 {:kg-edge/from "callerA" :kg-edge/to "target" :kg-edge/relation :depends-on :kg-edge/confidence 0.85}
                 {:kg-edge/from "callerB" :kg-edge/to "target" :kg-edge/relation :depends-on :kg-edge/confidence 0.9}]
          opts  {:relation :depends-on :neighbor-key :kg-edge/from :id-set #{"target"}
                 :edge->row-fn (fn [nid conf] {:qn nid :confidence conf})}
          rows  (eh/select-neighbors edges opts)]
      (is (= 2 (count rows)) "callerA's duplicate edge collapsed")
      (is (= 2 (count (distinct (map :qn rows)))) "one row per distinct caller")
      (is (= 0.95 (:confidence (first (filter #(= "callerA" (:qn %)) rows))))
          "kept the higher-confidence edge"))))

(deftest dedup-edges-preserves-distinct-relations
  (testing "edges differing only in relation between the same pair are NOT merged"
    (let [edges [{:kg-edge/from "a" :kg-edge/to "b" :kg-edge/relation :depends-on :kg-edge/confidence 0.9}
                 {:kg-edge/from "a" :kg-edge/to "b" :kg-edge/relation :implements :kg-edge/confidence 0.8}]]
      (is (= 2 (count (eh/dedup-edges edges))) "relation is part of the dedup key"))))
