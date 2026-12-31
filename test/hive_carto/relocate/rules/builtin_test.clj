;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.relocate.rules.builtin-test
  "The four refusal reasons the relocation planner ships, as independent rules.

   THE HEADLINE is that what used to be one inlined `or` of disjuncts is now
   four rules that fire independently: a draft carrying three faults reports
   three violations with their subjects, instead of collapsing to a single
   opaque `true`. :rule/target-clean is UNWAIVABLE — no waiver may turn a dirty
   target into a warning."
  (:require [clojure.test :refer [deftest testing is]]
            [malli.core :as m]
            [hive-carto.relocate.core.rules :as rules]
            [hive-carto.relocate.core.schema :as schema]
            [hive-carto.relocate.rules.builtin :as builtin]))

(def ^:private clean-draft
  "A draft manifest that trips no built-in rule."
  {:manifest/target-clean?     true
   :manifest/cycles            []
   :manifest/unrooted          []
   :manifest/off-target-layout []})

(defn- fire [draft] (rules/apply-rules (builtin/rule-chain) draft))
(defn- ids  [vs]    (mapv :rule/id vs))
(defn- by-id [vs id] (first (filter #(= id (:rule/id %)) vs)))

;; ============================================================================
;; The chain
;; ============================================================================

(deftest the-built-in-chain-is-registered-in-report-order
  (is (= [:rule/target-clean :rule/no-cycles :rule/all-rooted :rule/on-target-layout]
         (mapv :rule/id (builtin/rule-chain))))
  (testing "every built-in is a conforming Rule"
    (is (every? rules/valid-rule? (builtin/rule-chain))))
  (testing "every built-in refuses — none of these four is advisory"
    (is (every? #(= :block (:rule/severity %)) (builtin/rule-chain)))))

(deftest a-clean-draft-produces-no-violations-and-no-refusal
  (let [vs (fire clean-draft)]
    (is (= [] vs))
    (is (false? (rules/refuse? vs)))))

;; ============================================================================
;; One rule per disjunct — each fires on its own fault alone
;; ============================================================================

(deftest each-refusal-reason-fires-independently

  (testing "a dirty target trips :rule/target-clean and nothing else"
    (let [vs (fire (assoc clean-draft :manifest/target-clean? false))]
      (is (= [:rule/target-clean] (ids vs)))
      (is (true? (rules/refuse? vs)))))

  (testing "a dependency cycle trips :rule/no-cycles and names the namespaces"
    (let [vs (fire (assoc clean-draft :manifest/cycles [["a.b" "a.c"]]))
          v  (by-id vs :rule/no-cycles)]
      (is (= [:rule/no-cycles] (ids vs)))
      (is (= ["a.b" "a.c"] (:violation/subjects v)))
      (is (true? (rules/refuse? vs)))))

  (testing "an unrooted claimed file trips :rule/all-rooted and names the file"
    (let [vs (fire (assoc clean-draft :manifest/unrooted ["/repo/src/wrong/place.clj"]))
          v  (by-id vs :rule/all-rooted)]
      (is (= [:rule/all-rooted] (ids vs)))
      (is (= ["/repo/src/wrong/place.clj"] (:violation/subjects v)))
      (is (true? (rules/refuse? vs)))))

  (testing "an off-layout target trips :rule/on-target-layout and names the path"
    (let [vs (fire (assoc clean-draft :manifest/off-target-layout ["/tgt/nope/a.clj"]))
          v  (by-id vs :rule/on-target-layout)]
      (is (= [:rule/on-target-layout] (ids vs)))
      (is (= ["/tgt/nope/a.clj"] (:violation/subjects v)))
      (is (true? (rules/refuse? vs))))))

(deftest simultaneous-faults-are-all-reported-not-collapsed
  (testing "the inlined `or` answered `true` once; the chain answers with every
            reason, so a review sees all the work in one pass"
    (let [vs (fire (assoc clean-draft
                          :manifest/target-clean?     false
                          :manifest/cycles            [["a.b" "a.c"]]
                          :manifest/unrooted          ["/repo/src/wrong/place.clj"]
                          :manifest/off-target-layout ["/tgt/nope/a.clj"]))]
      (is (= [:rule/target-clean :rule/no-cycles :rule/all-rooted :rule/on-target-layout]
             (ids vs)))
      (is (every? #(m/validate schema/Violation %) vs))
      (is (true? (rules/refuse? vs))))))

;; ============================================================================
;; :rule/target-clean is UNWAIVABLE
;; ============================================================================

(deftest a-dirty-target-can-never-be-waived-down-to-a-warning
  (let [dirty (assoc clean-draft :manifest/target-clean? false)]

    (testing "the rule declares no :rule/waivable?, so a waiver is inert"
      (is (not (contains? builtin/target-clean-rule :rule/waivable?)))
      (let [vs (rules/apply-rules (builtin/rule-chain) dirty #{:rule/target-clean})]
        (is (= [:block] (mapv :rule/severity vs)))
        (is (true? (rules/refuse? vs)))))

    (testing "waiving the whole chain still refuses a dirty target"
      (let [all (set (map :rule/id (builtin/rule-chain)))
            vs  (rules/apply-rules (builtin/rule-chain) dirty all)]
        (is (true? (rules/refuse? vs)))))))

;; ============================================================================
;; The registry seam (OCP)
;; ============================================================================

(deftest registration-is-idempotent-by-id-and-validated
  (testing "re-registering a built-in replaces it in place — no duplicate, no
            reordering (this is what makes an ns reload safe)"
    (let [before (builtin/rule-chain)]
      (builtin/register-rule! builtin/no-cycles-rule)
      (is (= (mapv :rule/id before) (mapv :rule/id (builtin/rule-chain))))
      (is (= before (builtin/rule-chain)))))

  (testing "a malformed rule is refused at registration, not at fold time"
    (is (thrown? clojure.lang.ExceptionInfo
                 (builtin/register-rule! {:rule/id :rule/broken :rule/severity :block})))
    (is (thrown? clojure.lang.ExceptionInfo
                 (builtin/register-rule! {:rule/id       :rule/broken
                                          :rule/severity :whatever
                                          :rule/check    (fn [_] nil)})))
    (is (not-any? #(= :rule/broken (:rule/id %)) (builtin/rule-chain)))))
