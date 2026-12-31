;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.candidate.certified-action-test
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.artisan.action-algebra.core :as aa]
            [hive-carto.candidate.certified-action :as certified]
            [hive-carto.candidate.fixtures :as fixtures]
            [hive-contracts.candidate.world :as world]
            [hive-dsl.result :as r]))

(def source-world (fixtures/sealed-world "a"))
(def target-world (fixtures/sealed-world "b"))

(def proven-structural
  {:tier :structural
   :verdict :proven
   :obligations #{}
   :anchors #{"demo/f"}
   :evidence {:statuses {:structural :ok}}})

(def verified-behavior
  {:verdict :verified
   :required? true})

(def plan-verdict
  {:action {:adt/type :Action
            :adt/variant :action/make-pure
            :qn "demo/f"
            :effects #{:io}}
   :law {:ok? true :violations [] :blocking []}
   :patch {:adt/type :CartoPatch
           :adt/variant :patch/replace-form
           :qn "demo/f"
           :new-body "(defn f [] :pure)"}
   :patch-status :compiled
   :consequence {:executable? true :op-count 1 :files-touched #{"demo.clj"}}
   :reversible? true})

(def valid-input
  {:plan-result (r/ok plan-verdict)
   :certificate proven-structural
   :behavior verified-behavior
   :required-tier :structural
   :source-world source-world
   :target-world target-world})

(deftest accepted-edge-proves-only-its-transition
  (let [result (certified/admit valid-input)
        edge (:ok result)]
    (is (r/ok? result) (pr-str result))
    (is (certified/certified-action? edge))
    (is (= :verified (get-in edge [:edge/assurance :transition])))
    (is (= :unknown (get-in edge [:edge/assurance :path])))
    (is (= :unknown (get-in edge [:edge/assurance :goal])))
    (is (= :unknown (get-in edge [:edge/assurance :optimality])))
    (is (= (world/sha256 (:edge/patch edge)) (:edge/patch-digest edge)))))

(deftest rejection-truth-table-is-strict
  (let [cases
        [{:name "non-result plan"
          :expected :certified-action/invalid-plan-result
          :input (assoc valid-input :plan-result plan-verdict)}
         {:name "plan error"
          :expected :certified-action/plan-rejected
          :input (assoc valid-input :plan-result (r/err :law-violation))}
         {:name "law false"
          :expected :certified-action/law-rejected
          :input (assoc valid-input :plan-result
                        (r/ok (assoc plan-verdict :law {:ok? false})))}
         {:name "no executable patch"
          :expected :certified-action/non-executable
          :input (assoc valid-input :plan-result
                        (r/ok (-> plan-verdict
                                  (assoc :patch nil :patch-status
                                         (r/err :needs-source))
                                  (assoc-in [:consequence :executable?] false))))}
         {:name "invalid certificate"
          :expected :certified-action/invalid-certificate
          :input (assoc valid-input :certificate {:tier :structural})}
         {:name "certificate refuted"
          :expected :certified-action/certificate-refuted
          :input (assoc-in valid-input [:certificate :verdict] :refuted)}
         {:name "review-only"
          :expected :certified-action/certificate-needs-review
          :input (assoc-in valid-input [:certificate :verdict] :needs-review)}
         {:name "unknown certificate"
          :expected :certified-action/certificate-unknown
          :input (assoc-in valid-input [:certificate :verdict] :unknown)}
         {:name "unknown requested tier"
          :expected :certified-action/invalid-required-tier
          :input (assoc valid-input :required-tier :imaginary)}
         {:name "tier shortfall"
          :expected :certified-action/tier-shortfall
          :input (assoc valid-input :required-tier :malli)}
         {:name "invalid behavior shape"
          :expected :certified-action/invalid-behavior-verdict
          :input (assoc valid-input :behavior {:verdict :verified})}
         {:name "behavior abstains"
          :expected :certified-action/behavior-abstain
          :input (assoc valid-input :behavior
                        {:verdict :abstain :required? true})}
         {:name "behavior refutes"
          :expected :certified-action/behavior-refuted
          :input (assoc valid-input :behavior
                        {:verdict :divergent :required? true})}
         {:name "stale source world"
          :expected :certified-action/source-world-invalid
          :input (assoc valid-input :source-world
                        (assoc source-world :world/hash
                               (apply str (repeat 64 "f"))))}
         {:name "stale target world"
          :expected :certified-action/target-world-invalid
          :input (assoc valid-input :target-world
                        (assoc target-world :world/hash
                               (apply str (repeat 64 "f"))))}
         {:name "no transition"
          :expected :certified-action/no-transition
          :input (assoc valid-input :target-world source-world)}]]
    (doseq [{:keys [name expected input]} cases]
      (testing name
        (is (= expected (:error (certified/admit input))))))))

(deftest a-real-aa-plan-can-be-admitted
  (let [action {:adt/type :Action
                :adt/variant :action/extract-effect-to-boundary
                :qn "demo/f"
                :boundary-ns "demo.boundary"
                :effects #{:io}}
        ctx {:source {"demo/f" "(defn f [] (io!) 1)"}
             :file-of {"demo/f" "demo.clj"
                       "demo.boundary" "demo/boundary.clj"}
             :proposed {"demo/f" "(defn f [] 1)"
                        "demo.boundary" "(defn f-io [] (io!))"}}
        plan-result (aa/plan action ctx)
        result (certified/admit
                (assoc valid-input
                       :plan-result plan-result
                       :behavior {:verdict :verified :required? true}))]
    (is (r/ok? plan-result) (pr-str plan-result))
    (is (r/ok? result) (pr-str result))
    (is (= action (get-in result [:ok :edge/action])))
    (is (true? (get-in result [:ok :edge/reversible?])))))

