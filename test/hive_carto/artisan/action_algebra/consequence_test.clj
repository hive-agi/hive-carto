;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.consequence-test
  "Consequence as a value, and the difference between nothing and no answer.

   Most of what this file pins is abstention. A consequence that reported
   zero callers when nobody looked would be a measurement nobody took, and a
   caller would act on it exactly as if it were one."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.artisan.action-algebra.consequence :as sut]
            [hive-carto.artisan.action-algebra.contract :as contract]
            [malli.core :as m]))

(def ^:private valid? (m/validator sut/Consequence))

(defn- planned
  ([] (planned {}))
  ([over]
   (merge {:mallify/qn "demo/subject"
           :mallify/patch nil
           :mallify/law-ok? true
           :mallify/reversible? true}
          over)))

(deftest a_consequence_is_a_value_conforming_to_its_schema
  (let [c (sut/consequence (planned) {:callers ["a/x"] :related-memories ["m-1"]})]
    (is (valid? c) (str "not a Consequence: " (pr-str c)))
    (is (= "demo/subject" (:consequence/qn c)))
    (is (true? (:consequence/law-ok? c)))
    (is (true? (:consequence/reversible? c)))
    (is (= ["a/x"] (:consequence/callers c)))
    (is (= ["m-1"] (:consequence/stale-memories c)))))

(deftest an_unobserved_layer_abstains_and_is_not_a_zero
  (testing "no ctx at all leaves every resolved layer nil"
    (let [c (sut/consequence (planned) nil)]
      (is (valid? c))
      (is (nil? (:consequence/callers c)) "nil, NOT []")
      (is (nil? (:consequence/stale-memories c)))
      (is (nil? (:consequence/compiles? c)))))
  (testing "but observing an EMPTY caller set is a real observation"
    (let [c (sut/consequence (planned) {:callers [] :related-memories []})]
      (is (= [] (:consequence/callers c)))
      (is (= [] (:consequence/stale-memories c)))))
  (testing "the distinction survives into blast-radius"
    (is (nil? (sut/blast-radius (sut/consequence (planned) nil))))
    (is (= 0 (sut/blast-radius (sut/consequence (planned) {:callers []}))))))

(deftest compiles_is_asked_never_assumed
  (testing "omitted -> unobserved"
    (is (nil? (:consequence/compiles? (sut/consequence (planned) {})))))
  (testing "asked -> answered"
    (is (true? (:consequence/compiles?
                (sut/consequence (planned) {} {:compiles-fn (constantly true)}))))
    (is (false? (:consequence/compiles?
                 (sut/consequence (planned) {} {:compiles-fn (constantly false)})))))
  (testing "a checker that throws abstains rather than reporting failure"
    (is (nil? (:consequence/compiles?
               (sut/consequence (planned) {}
                                {:compiles-fn (fn [_] (throw (ex-info "boom" {})))}))))))

(deftest the_tier_is_capped_by_the_evidence_behind_the_contract
  (testing "static evidence discharges nothing, and the prediction says so"
    (is (= :none (:consequence/tier
                  (sut/consequence (planned) {}
                                   {:provenance (contract/inferred-static "src")})))))
  (testing "a human declaration is not capped down"
    (is (= :proof (:consequence/tier
                   (sut/consequence (planned) {} {:provenance (contract/declared)})))))
  (testing "no provenance offered -> no tier claimed"
    (is (nil? (:consequence/tier (sut/consequence (planned) {}))))))

(deftest predict_covers_every_planned_row_against_the_planning_territory
  (let [asked  (atom [])
        ctx-fn (fn [qn] (swap! asked conj qn) {:callers [(str qn "-caller")]})
        report {:mallify/planned [(planned {:mallify/qn "demo/a"})
                                  (planned {:mallify/qn "demo/b"})]}
        out    (sut/predict report ctx-fn)]
    (is (= 2 (count out)))
    (is (every? valid? out))
    (is (= ["demo/a" "demo/b"] (mapv :consequence/qn out)))
    (is (= ["demo/a" "demo/b"] @asked) "asked the SAME ctx-fn planning used")
    (is (= ["demo/a-caller"] (:consequence/callers (first out)))))
  (testing "a ctx-fn that throws for one row abstains for that row only"
    (let [ctx-fn (fn [qn] (if (= "demo/a" qn) (throw (ex-info "no" {})) {:callers []}))
          out    (sut/predict {:mallify/planned [(planned {:mallify/qn "demo/a"})
                                                 (planned {:mallify/qn "demo/b"})]}
                              ctx-fn)]
      (is (nil? (:consequence/callers (first out))))
      (is (= [] (:consequence/callers (second out)))))))
