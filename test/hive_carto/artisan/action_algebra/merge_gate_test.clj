;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.artisan.action-algebra.merge-gate-test
  "CARTO-RBT-A2 — pure merge-gate decision: A0 plan-merge status x B0 verdict."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-carto.artisan.action-algebra.merge-gate :as gate]))

(def ^:private auto {:status :auto :base "r" :merged-patch :PATCH
                     :a-patch :A :b-patch :B})

(deftest auto-plus-verified-is-ready
  (let [d (gate/gate-decision auto {:verdict :verified})]
    (is (= :ready (:decision d)))
    (is (= :PATCH (:merged-patch d)))
    (is (= "r" (:base d)))
    (is (gate/ready? d))))

(deftest auto-plus-not-required-is-ready
  (testing "make-pure-style merges (no behaviour obligation) are ready"
    (let [d (gate/gate-decision auto {:verdict :not-required})]
      (is (= :ready (:decision d)))
      (is (gate/ready? d)))))

(deftest auto-plus-abstain-is-review-not-ready
  (testing "structurally auto but behaviour UNVERIFIED => held for review, never auto-advanced"
    (let [d (gate/gate-decision auto {:verdict :abstain :behavior :skipped})]
      (is (= :review (:decision d)))
      (is (not (gate/ready? d)))
      (is (= {:verdict :abstain :behavior :skipped} (:verification d))))))

(deftest auto-plus-no-verdict-is-review
  (testing "oracle not run (nil verdict) is treated as unverified => review"
    (let [d (gate/gate-decision auto nil)]
      (is (= :review (:decision d)))
      (is (not (gate/ready? d))))))

(deftest auto-plus-divergent-is-blocked
  (let [d (gate/gate-decision auto {:verdict :divergent :behavior :divergent})]
    (is (= :blocked (:decision d)))
    (is (not (gate/ready? d)))))

(deftest structural-conflict-passes-through
  (let [mr {:status :conflict :base "r" :conflicts [{:type :replace-replace}]}
        d  (gate/gate-decision mr nil)]
    (is (= :conflict (:decision d)))
    (is (= [{:type :replace-replace}] (:conflicts d)))
    (is (not (gate/ready? d)))))

(deftest disjoint-roots-and-unknown-tip-are-no-base
  (is (= :no-base (:decision (gate/gate-decision {:status :disjoint-roots} nil))))
  (is (= :no-base (:decision (gate/gate-decision {:status :unknown-tip :tip "x"} nil))))
  (is (not (gate/ready? (gate/gate-decision {:status :disjoint-roots} nil)))))
