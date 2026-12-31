;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.candidate.partition-trifecta-test
  (:require
   [clojure.test :refer [is]]
   [clojure.test.check.generators :as gen]
   [hive-carto.candidate.partition :as partition]
   [hive-dsl.result :as r]
   [hive-test.trifecta :refer [deftrifecta]]
   [malli.core :as m]))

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

(def default-request
  {:graph graph
   :baseline baseline
   :options {}})

(def expected-contract
  {:status :ok
   :baseline-first? true
   :at-least-three-alternatives? true
   :distinct? true
   :all-schema-valid? true})

(defn partition-contract
  [{:keys [graph baseline options]}]
  (let [result (partition/generate graph baseline options)]
    (if (r/ok? result)
      (let [candidates (get-in result [:ok :partition/candidates])
            blocks (mapv :partition/blocks candidates)]
        {:status :ok
         :baseline-first? (true? (:partition/baseline?
                                  (first candidates)))
         :at-least-three-alternatives?
         (<= 3 (count (remove :partition/baseline? candidates)))
         :distinct? (= (count blocks) (count (distinct blocks)))
         :all-schema-valid?
         (every? #(m/validate partition/LayoutCandidate %) candidates)})
      {:status :error
       :error (:error result)})))

(def partition-contract-original partition-contract)

(defn partition-outcome?
  [outcome]
  (= expected-contract outcome))

(deftrifecta finite-partition-candidates
  hive-carto.candidate.partition-trifecta-test/partition-contract
  {:golden-path "test/golden/candidate/partition-contract.edn"
   :cases {:default default-request}
   :gen (gen/elements [default-request])
   :pred partition-outcome?
   :num-tests 40
   :mutations
   [["baseline-only"
     (fn [_]
       (assoc expected-contract :at-least-three-alternatives? false))]
    ["duplicate-layouts"
     (fn [_]
       (assoc expected-contract :distinct? false))]
    ["invalid-envelope"
     (fn [_] nil)]]
   :assert
   (fn []
     (is (= expected-contract
            (partition-contract default-request))))})
