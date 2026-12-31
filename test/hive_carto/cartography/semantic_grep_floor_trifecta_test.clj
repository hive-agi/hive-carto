;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.semantic-grep-floor-trifecta-test
  "Trifecta over the planner-wired semantic-grep tail
.

   Subject: `run-floor-contract` — `plan-params` then `rows->hits`, the pure
   half of `semantic-grep` once the backend has answered.

   Facets:
   - golden:   hits per case, with the planner's floor applied
   - property: no surviving hit scores below the floor the plan chose
   - mutation: dropping the floor, or ignoring a caller's :min-score, is caught"
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-carto.cartography.semantic-grep :as sg]
            [hive-carto.cartography.retrieval.planner :as planner]))

(defn- row [id qn score]
  {:entry-id id :score score :qn qn :content "(defn f [])"
   :tags ["carto" (str "qn:" qn) "ns:a" "form:defn" "vis:public"]})

(def ^:private cases
  {:nl-floor     {:params {:query "how are rows projected to hits" :limit 5}
                  :rows [(row "e1" "a/f" 0.66) (row "e2" "a/g" 0.44) (row "e3" "a/h" 0.45)]}
   :bare-floor   {:params {:query "rows->hits" :limit 5}
                  :rows [(row "e1" "a/f" 0.43) (row "e2" "a/g" 0.41)]}
   :caller-floor {:params {:query "rows->hits" :limit 5 :min-score 0.7}
                  :rows [(row "e1" "a/f" 0.71) (row "e2" "a/g" 0.69)]}
   :nil-score    {:params {:query "x y" :limit 5}
                  :rows [(row "e1" "a/f" nil)]}
   :cap-after    {:params {:query "x y" :limit 1}
                  :rows [(row "e1" "a/f" 0.2) (row "e2" "a/g" 0.5) (row "e3" "a/h" 0.6)]}})

(defn run-floor-contract
  "Plan the params, then project `rows` through the floored tail."
  [{:keys [params rows]}]
  (sg/rows->hits (sg/plan-params params) rows))

(def ^:private gen-case
  (gen/let [q (gen/elements ["rows->hits" "how does fusion rank" "alpha beta" "x"])
            floor (gen/elements [nil 0.3 0.6])
            scores (gen/vector (gen/double* {:min 0.0 :max 1.0 :NaN? false}) 0 8)]
    {:params (cond-> {:query q :limit 5} floor (assoc :min-score floor))
     :rows (vec (map-indexed #(row (str "e" %1) (str "a/f" %1) %2) scores))}))

(defn- floor-of [{:keys [params]}]
  (:min-score (sg/plan-params params)))

#_{:clj-kondo/ignore [:unresolved-symbol]}
(deftrifecta semgrep-floor-contract
  hive-carto.cartography.semantic-grep-floor-trifecta-test/run-floor-contract
  {:golden-path   "test/golden/cartography/semantic-grep/floor.edn"
   :cases         cases
   :gen           gen-case
   :pred          vector?
   :property-type :pred
   :num-tests     100
   :mutations
   [["no-floor"
     (fn [{:keys [params rows]}]
       (sg/rows->hits (dissoc (sg/plan-params params) :min-score) rows))]
    ["planner-overrides-caller"
     (fn [{:keys [params rows]}]
       (sg/rows->hits (sg/plan-params (dissoc params :min-score)) rows))]]})

(deftest no-hit-below-the-planned-floor
  (doseq [c (gen/sample gen-case 200)]
    (let [floor (floor-of c)]
      (is (every? #(>= (:score %) floor) (run-floor-contract c))))))

(deftest plan-params-shapes-and-floors
  (testing "the floor is the planner's per-kind threshold"
    (is (= (:threshold (planner/plan-request {:text "rows->hits"}))
           (:min-score (sg/plan-params {:query "rows->hits"})))))
  (testing "the instruct wrapper is stripped from the embedded text, :query untouched"
    (let [q "Instruct: find code\nQuery: fusion rank"
          p (sg/plan-params {:query q})]
      (is (= "fusion rank" (:embed-query p)))
      (is (= q (:query p)))))
  (testing "a caller's floor wins"
    (is (= 0.1 (:min-score (sg/plan-params {:query "x" :min-score 0.1}))))))
