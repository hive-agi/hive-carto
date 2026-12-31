;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.candidate.seal-test
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-carto.candidate.seal :as seal]
            [hive-contracts.candidate.world :as world]
            [hive-dsl.result :as r]
            [hive-schemas.test :as schemas-test]
            [hive-test.trifecta :as trifecta]))

(schemas-test/deftrifecta-from-schema verification-evidence-value
  clojure.core/identity
  {:in seal/VerificationEvidence
   :out seal/VerificationEvidence
   :rel =
   :mutation true
   :num-tests 40})

(trifecta/deftrifecta verification-status-behavior
  seal/verification-status
  {:gen (gen/vector (gen/elements [:verified :refuted :abstain]) 0 8)
   :pred #{:verified :refuted :abstain}
   :num-tests 40
   :mutations [["always-verified" (constantly :verified)]
               ["always-abstain" (constantly :abstain)]]
   :assert (fn []
             (is (= :verified
                    (seal/verification-status [:verified :verified])))
             (is (= :abstain
                    (seal/verification-status [:verified :abstain])))
             (is (= :refuted
                    (seal/verification-status [:abstain :refuted]))))})

(defn- snapshot-ref
  [system ch]
  {:snapshot/system system
   :snapshot/id (str (name system) "-" ch)
   :snapshot/hash (apply str (repeat 64 ch))
   :snapshot/lineage "candidate-lineage"
   :snapshot/as-of (str (name system) "-as-of-" ch)})

(defn- sealed-world
  [ch]
  (:ok
   (world/seal-world
    {:world/version 1
     :world/source (snapshot-ref :git ch)
     :world/carto (snapshot-ref :carto ch)
     :world/action-algebra (snapshot-ref :action-algebra ch)})))

(defn- reprojection
  [world-ref]
  {:reprojection/world-basis-hash (:world/basis-hash world-ref)
   :reprojection/source-hash
   (get-in world-ref [:world/source :snapshot/hash])
   :reprojection/carto-hash
   (get-in world-ref [:world/carto :snapshot/hash])
   :reprojection/status :complete})

(defn- evidence
  [world-ref]
  [{:evidence/rung :build
    :evidence/status :verified
    :evidence/world-basis-hash (:world/basis-hash world-ref)
    :evidence/source (:world/source world-ref)}
   {:evidence/rung :contracts
    :evidence/status :verified
    :evidence/world-basis-hash (:world/basis-hash world-ref)
    :evidence/source (:world/carto world-ref)}])

(defn- objectives
  [world-ref coupling churn]
  {:coupling
   {:metric/value coupling
    :metric/source (:world/carto world-ref)
    :metric/status :measured}
   :churn
   {:metric/value churn
    :metric/source (:world/source world-ref)
    :metric/status :measured}})

(defn- path
  [world-ref status]
  {:path/source-world-hash (apply str (repeat 64 "b"))
   :path/target-world-hash (:world/hash world-ref)
   :path/edge-ids [(apply str (repeat 64 "c"))]
   :path/status status})

(deftest verification-binds-world-path-and-objective-comparison
  (let [world-ref (sealed-world "a")
        result
        (seal/bind-verification
         world-ref
         (reprojection world-ref)
         (evidence world-ref)
         (objectives world-ref 4 3)
         (objectives world-ref 5 2)
         (path world-ref :verified))
        candidate-seal (:ok result)]
    (is (r/ok? result) (pr-str result))
    (is (seal/candidate-seal? candidate-seal))
    (is (= :verified (:seal/status candidate-seal)))
    (is (= :verified
           (get-in candidate-seal [:seal/assurance :transition])))
    (is (= :verified
           (get-in candidate-seal [:seal/assurance :path])))
    (is (= :unknown
           (get-in candidate-seal [:seal/assurance :goal])))
    (is (= :unknown
           (get-in candidate-seal [:seal/assurance :optimality])))
    (is (= {:churn -1.0 :coupling 1.0}
           (:seal/delta candidate-seal)))
    (is (not (seal/candidate-seal?
              (assoc candidate-seal :seal/status :abstain))))))

(deftest abstention-never-upgrades-assurance
  (let [world-ref (sealed-world "a")
        actual (assoc (objectives world-ref 5 2)
                      :churn
                      {:metric/source (:world/source world-ref)
                       :metric/status :abstain
                       :metric/reason :missing-churn})
        result (seal/bind-verification
                world-ref
                (reprojection world-ref)
                (evidence world-ref)
                (objectives world-ref 4 3)
                actual
                (path world-ref :verified))]
    (is (r/ok? result) (pr-str result))
    (is (= :abstain (get-in result [:ok :seal/status])))
    (is (= world/default-assurance
           (get-in result [:ok :seal/assurance])))
    (is (not (contains? (get-in result [:ok :seal/delta]) :churn)))))

(deftest stale-unsealed-and-mismatched-evidence-is-refused
  (let [world-ref (sealed-world "a")
        predicted (objectives world-ref 4 3)
        actual (objectives world-ref 5 2)
        args [(reprojection world-ref)
              (evidence world-ref)
              predicted
              actual
              (path world-ref :verified)]
        invoke (fn [w [reproject verify p a path-witness]]
                 (seal/bind-verification
                  w reproject verify p a path-witness))]
    (testing "unsealed or tampered world"
      (is (= :candidate-seal/invalid-world
             (:error
              (invoke (dissoc world-ref :world/hash) args)))))
    (testing "stale evidence basis"
      (is (= :candidate-seal/stale-evidence
             (:error
              (invoke world-ref
                      (assoc args 1
                             (mapv #(assoc %
                                           :evidence/world-basis-hash
                                           (apply str (repeat 64 "f")))
                                   (evidence world-ref))))))))
    (testing "evidence from a snapshot outside the world"
      (is (= :candidate-seal/evidence-source-mismatch
             (:error
              (invoke world-ref
                      (assoc-in args
                                [1 0 :evidence/source]
                                (snapshot-ref :git "d")))))))
    (testing "owed reprojection"
      (is (= :candidate-seal/reprojection-owed
             (:error
              (invoke world-ref
                      (assoc args 0
                             (assoc (reprojection world-ref)
                                    :reprojection/status :owed
                                    :reprojection/owed [:carto])))))))
    (testing "path targeting another world"
      (is (= :candidate-seal/path-target-mismatch
             (:error
              (invoke world-ref
                      (assoc-in args
                                [4 :path/target-world-hash]
                                (apply str (repeat 64 "e"))))))))
    (testing "metric key omission"
      (is (= :candidate-seal/objective-key-mismatch
             (:error
              (invoke world-ref
                      (assoc args 3 (dissoc actual :churn)))))))))

(deftest reconciliation-is-exact-or-explicitly-owed
  (let [a (sealed-world "a")
        b (sealed-world "b")
        same (:ok (seal/reconciliation-state a a))
        moved (:ok (seal/reconciliation-state a b))]
    (is (= :same (:reconciliation/status same)))
    (is (empty? (:reconciliation/owed same)))
    (is (= :owed (:reconciliation/status moved)))
    (is (= #{:source :carto :action-algebra :world-seal}
           (set (:reconciliation/owed moved))))))
