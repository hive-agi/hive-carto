;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.candidate.pareto-trifecta-test
  (:require
   [clojure.test :refer [is]]
   [clojure.test.check.generators :as gen]
   [hive-carto.candidate.fixtures :as fixtures]
   [hive-carto.candidate.pareto :as pareto]
   [hive-dsl.result :as r]
   [hive-test.trifecta :refer [deftrifecta]]))

(def source-ref
  (fixtures/snapshot-ref :carto "b"))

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

(def default-request
  {:initial [root]
   :expand expansion
   :options {:objective-keys [:coupling :reach]
             :beam-width 10
             :max-depth 3
             :max-explored 20
             :max-results 10}})

(def expected-contract
  {:status :ok
   :ids ["a" "b" "c"]
   :no-dominated? true
   :optimality :bounded
   :truncated? false})

(defn no-dominated?
  [points objective-keys]
  (every?
   (fn [candidate]
     (not-any? #(and (not= (:pareto/id candidate)
                           (:pareto/id %))
                     (pareto/dominates?
                      objective-keys
                      %
                      candidate))
               points))
   points))

(defn pareto-contract
  [{:keys [initial expand options]}]
  (let [result (pareto/search initial expand options)]
    (if (r/ok? result)
      (let [report (:ok result)
            points (:search/results report)]
        {:status :ok
         :ids (mapv :pareto/id points)
         :no-dominated? (no-dominated?
                         points
                         (:objective-keys options))
         :optimality (get-in report [:search/assurance :optimality])
         :truncated? (:search/truncated? report)})
      {:status :error
       :error (:error result)})))

(def pareto-contract-original pareto-contract)

(defn pareto-outcome?
  [outcome]
  (= expected-contract outcome))

(deftrifecta bounded-pareto-front
  hive-carto.candidate.pareto-trifecta-test/pareto-contract
  {:golden-path "test/golden/candidate/pareto-contract.edn"
   :cases {:default default-request}
   :gen (gen/elements [default-request])
   :pred pareto-outcome?
   :num-tests 40
   :mutations
   [["empty-front"
     (fn [_]
       (assoc expected-contract :ids []))]
    ["keep-dominated"
     (fn [_]
       (assoc expected-contract :ids ["a" "b" "c" "d"]))]
    ["invent-optimality"
     (fn [_]
       (assoc expected-contract :optimality :global))]]
   :assert
   (fn []
     (is (= expected-contract
            (pareto-contract default-request))))})
