;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.candidate.objective-test
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.candidate.fixtures :as fixtures]
            [hive-carto.candidate.objective :as objective]
            [hive-dsl.result :as r]
            [hive-contracts.candidate.world :as world]))

(def world-ref (fixtures/sealed-world "a"))

(def graph
  {:nodes #{"demo/a" "demo/b" "demo/c" "demo/d"}
   :edges #{["demo/a" "demo/b"]
            ["demo/b" "demo/a"]
            ["demo/b" "demo/c"]
            ["demo/c" "demo/d"]}})

(def baseline
  {"demo/a" :one
   "demo/b" :one
   "demo/c" :one
   "demo/d" :one})

(def candidate
  {"demo/a" :one
   "demo/b" :one
   "demo/c" :two
   "demo/d" :two})

(def base-config
  {:baseline-assignment baseline
   :max-coupling 0
   :max-public 0
   :size-lo 1
   :size-hi 4
   :strata {"demo/a" 2 "demo/b" 2 "demo/c" 1 "demo/d" 0}})

(def evidence
  {:baseline-transitive-reach 10
   :transitive-reach 7
   :owner-of {"demo/a" :team-a
              "demo/b" :team-a
              "demo/c" :team-b
              "demo/d" :team-b}
   :owner-for-partition {:one :team-a :two :team-b}
   :churn-of {"demo/a" 1.0
              "demo/b" 2.0
              "demo/c" 3.0
              "demo/d" 4.0}
   :evidence/world-hash (:world/hash world-ref)
   :evidence/carto-hash
   (get-in world-ref [:world/carto :snapshot/hash])
   :evidence/source-hash
   (get-in world-ref [:world/source :snapshot/hash])})

(def config
  (assoc base-config :evidence-hash (world/sha256 evidence)))

(deftest evaluation-is-deterministic-bound-and-explicit
  (let [a (objective/evaluate world-ref graph candidate config evidence)
        b (objective/evaluate world-ref graph candidate config evidence)
        result (:ok a)
        vector (:objective/vector result)]
    (is (r/ok? a) (pr-str a))
    (is (= a b))
    (is (= (:world/hash world-ref) (:objective/world-hash result)))
    (is (= (:world/carto world-ref)
           (get-in vector [:scc-count :metric/source])))
    (is (= (:world/source world-ref)
           (get-in vector [:churn :metric/source])))
    (is (= :measured (get-in vector [:ownership :metric/status])))
    (is (= 0 (get-in vector [:ownership :metric/value])))
    (is (= 7 (get-in vector [:transitive-reach :metric/value])))
    (is (= -3.0 (get-in result [:objective/delta :transitive-reach])))
    (is (contains? (:objective/delta result) :cut-edge-count))
    (is (every? #(contains? % :metric/source) (vals vector)))))

(deftest evidence-identity-is-bound-to-cache-and-world
  (let [changed (assoc evidence :transitive-reach 99)
        changed-config
        (assoc config :evidence-hash (world/sha256 changed))
        a (:ok (objective/evaluate
                world-ref graph candidate config evidence))
        same-config-rejected
        (objective/evaluate
         world-ref graph candidate config changed)
        b (:ok (objective/evaluate
                world-ref graph candidate changed-config changed))
        unbound-a
        (apply dissoc evidence
               [:evidence/world-hash
                :evidence/carto-hash
                :evidence/source-hash])
        unbound-b (assoc unbound-a :transitive-reach 99)
        rejected-a
        (objective/evaluate world-ref graph candidate config unbound-a)
        rejected-b
        (objective/evaluate world-ref graph candidate config unbound-b)]
    (is (= :objective/evidence-config-mismatch
           (:error same-config-rejected)))
    (is (= :abstain (:objective/status same-config-rejected)))
    (is (not (contains? same-config-rejected :ok)))
    (is (not= (:objective/evidence-hash a)
              (:objective/evidence-hash b)))
    (is (not= (:objective/config-hash a)
              (:objective/config-hash b)))
    (is (not= (:objective/input-hash a)
              (:objective/input-hash b)))
    (is (= 7
           (get-in a
                   [:objective/vector :transitive-reach :metric/value])))
    (is (= 99
           (get-in b
                   [:objective/vector :transitive-reach :metric/value])))
    (is (= :objective/evidence-unbound (:error rejected-a)))
    (is (= :objective/evidence-unbound (:error rejected-b)))
    (is (= :abstain (:objective/status rejected-a)))
    (is (= :abstain (:objective/status rejected-b)))
    (is (not (contains? rejected-a :ok)))
    (is (not (contains? rejected-b :ok)))
    (is (= :objective/evidence-world-mismatch
           (:error
            (objective/evaluate
             world-ref graph candidate config
             (assoc evidence :evidence/world-hash
                    (apply str (repeat 64 "f")))))))
    (is (= :objective/invalid-evidence
           (:error
            (objective/evaluate world-ref graph candidate config nil))))))

(deftest absent-evidence-abstains-instead-of-scoring-zero
  (let [result (:ok (objective/evaluate
                     world-ref graph candidate config {}))
        vector (:objective/vector result)]
    (doseq [metric [:transitive-reach :ownership :churn]]
      (testing (name metric)
        (is (= :abstain (get-in vector [metric :metric/status])))
        (is (not (contains? (get vector metric) :metric/value)))))
    (is (not (contains? (:objective/delta result) :transitive-reach)))))

(deftest invalid-world-and-incomplete-assignments-refuse
  (is (= :objective/invalid-world
         (:error
          (objective/evaluate
           (assoc world-ref :world/hash (apply str (repeat 64 "f")))
           graph candidate config evidence))))
  (is (= :objective/incomplete-assignment
         (:error
          (objective/evaluate world-ref graph
                              (dissoc candidate "demo/d")
                              config evidence))))
  (is (= :objective/missing-baseline
         (:error
          (objective/evaluate world-ref graph candidate
                              (dissoc config :baseline-assignment)
                              evidence)))))

