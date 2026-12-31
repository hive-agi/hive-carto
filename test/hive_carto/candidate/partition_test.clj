;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.candidate.partition-test
  (:require
   [clojure.test :refer [deftest is testing]]
   [hive-carto.candidate.partition :as partition]
   [hive-dsl.result :as r]
   [malli.core :as m]
   [hive-carto.artisan.action-algebra.action]))

(def graph
  {:nodes #{"a" "b" "c" "d" "e" "f" "g" "h"}
   :edges #{["a" "b"]
            ["b" "c"]
            ["c" "a"]
            ["c" "d"]
            ["d" "e"]
            ["e" "f"]
            ["f" "d"]
            ["f" "g"]
            ["g" "h"]}})

(def baseline
  (zipmap (:nodes graph) (:nodes graph)))

(def normalized-default-constraints
  {:min-size 1
   :max-size 8
   :pinned-of {}
   :allowed-labels-of {}
   :forbidden-label-edges #{}})

(deftest default-generation-is-finite-distinct-and-deterministic
  (let [first-run (partition/generate graph baseline {})
        second-run (partition/generate graph baseline {})
        candidates (get-in first-run [:ok :partition/candidates])
        blocks (mapv :partition/blocks candidates)]
    (is (r/ok? first-run) (pr-str first-run))
    (is (= first-run second-run))
    (is (<= 4 (count candidates) 24))
    (is (:partition/baseline? (first candidates)))
    (is (= (partition/canonical-blocks baseline)
           (:partition/blocks (first candidates))))
    (is (= (count blocks) (count (distinct blocks))))
    (is (every? #(m/validate partition/LayoutCandidate %) candidates))
    (is (every? #(partition/feasible?
                  graph
                  (:partition/layout %)
                  normalized-default-constraints)
                candidates))))

(deftest hard-constraints-filter-before-candidates-escape
  (let [oversized {"a" :left
                   "b" :left
                   "c" :left
                   "d" :left
                   "e" :right
                   "f" :right
                   "g" :right
                   "h" :right}
        pairs {"a" :ab
               "b" :ab
               "c" :cd
               "d" :cd
               "e" :ef
               "f" :ef
               "g" :gh
               "h" :gh}
        result (partition/generate
                graph
                baseline
                {:constraints {:max-size 2}
                 :clusterer-configs []
                 :seed-layouts [oversized pairs]
                 :min-alternatives 1
                 :max-candidates 4})
        candidates (get-in result [:ok :partition/candidates])]
    (is (r/ok? result) (pr-str result))
    (is (= 2 (count candidates)))
    (is (= (partition/canonical-blocks pairs)
           (:partition/blocks (second candidates))))
    (is (not-any? #(= (partition/canonical-blocks oversized)
                      (:partition/blocks %))
                  candidates))
    (is (= 1 (get-in result [:ok :partition/rejected-count])))))

(deftest baseline-and-candidate-shortage-refuse-honestly
  (testing "incomplete baseline"
    (is (= :partition/incomplete-baseline
           (:error
            (partition/generate graph (dissoc baseline "h") {})))))
  (testing "baseline violates hard constraints"
    (is (= :partition/infeasible-baseline
           (:error
            (partition/generate
             graph
             baseline
             {:constraints {:max-partitions 1}
              :clusterer-configs []
              :min-alternatives 0
              :max-candidates 1})))))
  (testing "finite search does not fabricate alternatives"
    (let [result (partition/generate
                  graph
                  baseline
                  {:clusterer-configs []
                   :min-alternatives 3
                   :max-candidates 4})]
      (is (= :partition/insufficient-feasible-candidates
             (:error result)))
      (is (= 0 (:actual-alternatives result))))))

(deftest explicit-ownership-api-and-direction-constraints-are-hard
  (let [small-graph {:nodes #{"a" "b" "c" "d"}
                     :edges #{["a" "c"] ["b" "d"]}}
        aligned {"a" :left "b" :left "c" :right "d" :right}
        mixed {"a" :left "c" :left "b" :right "d" :right}
        base {:min-size 1
              :max-size 4
              :pinned-of {}
              :allowed-labels-of {}
              :owner-of {"a" :team-a "b" :team-a
                         "c" :team-b "d" :team-b}
              :max-owners-per-partition 1
              :max-public-api-per-partition 2
              :forbidden-label-edges #{}}]
    (is (partition/feasible? small-graph aligned base))
    (testing "mixed ownership is rejected before scoring"
      (is (not (partition/feasible? small-graph mixed base))))
    (testing "the public API surface has an explicit hard cap"
      (is (not (partition/feasible?
                small-graph aligned
                (assoc base :max-public-api-per-partition 1)))))
    (testing "forbidden dependency direction is checked on every edge"
      (is (not (partition/feasible?
                small-graph aligned
                (assoc base :forbidden-label-edges #{[:left :right]})))))))

(deftest alternatives-project-bounded-split-recipe-and-aa-sequences
  (let [pairs {"a" :ab "b" :ab
               "c" :cd "d" :cd
               "e" :ef "f" :ef
               "g" :gh "h" :gh}
        options {:clusterer-configs []
                 :seed-layouts [pairs]
                 :min-alternatives 1
                 :max-candidates 4
                 :max-actions-per-candidate 8
                 :projection {:source-ns "demo.monolith"
                              :source-file "src/demo/monolith.clj"}}
        first-run (partition/generate graph baseline options)
        second-run (partition/generate graph baseline options)
        candidate (second (get-in first-run [:ok :partition/candidates]))
        projection (:partition/projection candidate)
        actions (:projection/actions projection)
        targets (get-in projection [:projection/request :partition])]
    (is (r/ok? first-run) (pr-str first-run))
    (is (= first-run second-run))
    (is (nil? (:partition/projection
               (first (get-in first-run [:ok :partition/candidates])))))
    (is (= :carto/split-namespace (:projection/recipe projection)))
    (is (true? (get-in projection [:projection/request :preview?])))
    (is (= 8 (:projection/migration-cost projection)))
    (is (= 8 (count actions)))
    (is (every? hive-carto.artisan.action-algebra.action/action? actions))
    (is (= (:nodes graph)
           (set (mapcat :source-qns targets))))
    (is (= (count targets)
           (count (distinct (map :target-file targets)))))
    (testing "the configured action budget rejects oversized projections"
      (is (= :partition/insufficient-feasible-candidates
             (:error
              (partition/generate
               graph baseline
               (assoc options :max-actions-per-candidate 4))))))))
