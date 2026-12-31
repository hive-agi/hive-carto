;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.candidate.pareto-test
  (:require
   [clojure.test :refer [deftest is testing]]
   [hive-carto.candidate.fixtures :as fixtures]
   [hive-carto.candidate.pareto :as pareto]
   [hive-dsl.result :as r]))

(def source-ref
  (fixtures/snapshot-ref :carto "a"))

(defn measured
  [value]
  {:metric/value value
   :metric/source source-ref
   :metric/status :measured})

(defn point
  [id x y]
  {:pareto/id id
   :pareto/objectives {:coupling (measured x)
                       :reach (measured y)}
   :pareto/value {:layout id}})

(def root (point "root" 10 10))
(def a (point "a" 1 5))
(def b (point "b" 2 2))
(def c (point "c" 5 1))
(def d (point "d" 4 4))

(defn expansion
  [candidate]
  (if (= "root" (:pareto/id candidate))
    [a b c d]
    []))

(def options
  {:objective-keys [:coupling :reach]
   :beam-width 10
   :max-depth 3
   :max-explored 20
   :max-results 10})

(defn no-returned-point-is-dominated?
  [points]
  (every?
   (fn [candidate]
     (not-any? #(and (not= (:pareto/id candidate)
                           (:pareto/id %))
                     (pareto/dominates?
                      (:objective-keys options)
                      %
                      candidate))
               points))
   points))

(deftest conservative-dominance-and-front
  (is (pareto/dominates? [:coupling :reach] b d))
  (is (not (pareto/dominates? [:coupling :reach] a b)))
  (is (= ["a" "b" "c"]
         (mapv :pareto/id
               (pareto/pareto-front [d c b a] [:coupling :reach]))))
  (let [abstaining
        {:pareto/id "abstain"
         :pareto/objectives
         {:coupling (measured 0)
          :reach {:metric/source source-ref
                  :metric/status :abstain
                  :metric/reason :missing-evidence}}
         :pareto/value {:layout :unknown}}]
    (testing "abstention is incomparable, never numeric zero"
      (is (not (pareto/dominates?
                [:coupling :reach]
                abstaining
                b)))
      (is (not (pareto/dominates?
                [:coupling :reach]
                b
                abstaining)))
      (is (= #{"abstain" "b"}
             (set (map :pareto/id
                       (pareto/pareto-front
                        [b abstaining]
                        [:coupling :reach]))))))))

(deftest exhaustive-search-is-deterministic-bounded-and-nondominated
  (let [forward (pareto/search [root] expansion options)
        reverse-order
        (pareto/search [root] #(reverse (expansion %)) options)
        results (get-in forward [:ok :search/results])]
    (is (r/ok? forward) (pr-str forward))
    (is (= forward reverse-order))
    (is (= ["a" "b" "c"] (mapv :pareto/id results)))
    (is (no-returned-point-is-dominated? results))
    (is (= :bounded
           (get-in forward [:ok :search/assurance :optimality])))
    (is (false? (get-in forward [:ok :search/truncated?])))))

(deftest every-search-bound-keeps-assurance-honest
  (doseq [[label overrides reason]
          [[:beam {:beam-width 1} :beam-width]
           [:depth {:max-depth 1} :depth]
           [:budget {:max-explored 3} :budget]
           [:results {:max-results 2} :results]]]
    (testing (name label)
      (let [result (pareto/search [root]
                                  expansion
                                  (merge options overrides))
            report (:ok result)]
        (is (r/ok? result) (pr-str result))
        (is (= :unknown
               (get-in report [:search/assurance :optimality])))
        (is (:search/truncated? report))
        (is (contains? (:search/truncation-reasons report) reason))
        (is (no-returned-point-is-dominated?
             (:search/results report)))))))

(deftest visited-ids-close-cycles-and-conflicts-refuse
  (let [cyclic (fn [candidate]
                 (case (:pareto/id candidate)
                   "root" [a]
                   "a" [root]
                   []))
        result (pareto/search [root] cyclic options)]
    (is (r/ok? result) (pr-str result))
    (is (= 2 (get-in result [:ok :search/explored])))
    (is (= :bounded
           (get-in result [:ok :search/assurance :optimality]))))
  (let [conflict (point "a" 9 9)
        result (pareto/search
                [root]
                (fn [_] [a conflict])
                options)]
    (is (= :pareto/conflicting-point-id (:error result)))
    (is (= "a" (:pareto/id result)))))
