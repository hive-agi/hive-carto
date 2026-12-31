;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.relocate.core.rules-test
  "The refusal rule-chain algebra.

   THE HEADLINE is that the gate is fail-closed and the rule owns the severity.
   Every rule in a chain is evaluated independently — no short-circuit, so a
   refusal report lists every reason at once — and the decision is derived from
   the violations, never from the order in which they were produced. Only an
   explicit :warn is advisory: an unknown severity, a check that throws, a check
   that is missing, and a check that answers garbage all REFUSE."
  (:require [clojure.test :refer [deftest testing is]]
            [malli.core :as m]
            [hive-carto.relocate.core.rules :as rules]
            [hive-carto.relocate.core.schema :as schema]))

;; ============================================================================
;; Fixtures — rules keyed on distinct draft keys, so firing is independent
;; ============================================================================

(defn- rule
  "A rule at `severity` that fires when `k` is truthy in the draft."
  [id severity k & {:as extra}]
  (merge {:rule/id       id
          :rule/severity severity
          :rule/check    (fn [draft]
                           (when (get draft k)
                             [{:violation/message  (str (name id) " fired")
                               :violation/subjects [(str (name id) "-subject")]}]))}
         extra))

(def ^:private a-rule (rule :test/a :block :a?))
(def ^:private b-rule (rule :test/b :block :b?))
(def ^:private c-rule (rule :test/c :warn  :c?))

(def ^:private chain [a-rule b-rule c-rule])

(defn- ids [violations] (mapv :rule/id violations))

;; ============================================================================
;; Independence — every rule is asked, and only the tripped ones answer
;; ============================================================================

(deftest each-rule-fires-independently-of-the-others

  (testing "a draft that trips nothing yields no violations"
    (is (= [] (rules/apply-rules chain {}))))

  (testing "each rule fires on ITS OWN draft key and no other"
    (is (= [:test/a] (ids (rules/apply-rules chain {:a? true}))))
    (is (= [:test/b] (ids (rules/apply-rules chain {:b? true}))))
    (is (= [:test/c] (ids (rules/apply-rules chain {:c? true})))))

  (testing "a rule firing does NOT suppress the rules after it — the report
            lists every reason at once, in chain order"
    (is (= [:test/a :test/b :test/c]
           (ids (rules/apply-rules chain {:a? true :b? true :c? true})))))

  (testing "chain order is preserved, not sorted"
    (is (= [:test/b :test/a]
           (ids (rules/apply-rules [b-rule a-rule] {:a? true :b? true}))))))

;; ============================================================================
;; The gate — :warn is advisory, everything else refuses
;; ============================================================================

(deftest a-warn-does-not-refuse-but-a-block-does

  (testing "a :warn violation is reported WITHOUT refusing the plan"
    (let [vs (rules/apply-rules chain {:c? true})]
      (is (= [:warn] (mapv :rule/severity vs)))
      (is (false? (rules/refuse? vs)))))

  (testing "a :block violation refuses"
    (let [vs (rules/apply-rules chain {:a? true})]
      (is (= [:block] (mapv :rule/severity vs)))
      (is (true? (rules/refuse? vs)))))

  (testing "one :block outweighs any number of :warn"
    (is (true? (rules/refuse? (rules/apply-rules chain {:a? true :c? true})))))

  (testing "no violations at all is not a refusal"
    (is (false? (rules/refuse? [])))
    (is (false? (rules/refuse? nil)))))

(deftest an-unrecognized-severity-refuses-rather-than-proceeds
  (testing "only :warn is advisory — a severity the gate does not know blocks"
    (let [bad (rule :test/odd :info :odd?)]
      (is (not (rules/valid-rule? bad))
          "an unknown severity is not a conforming Rule in the first place")
      (is (true? (rules/refuse? (rules/apply-rules [bad] {:odd? true}))))))

  (testing "a violation with no severity at all blocks"
    (is (true? (rules/blocking? {:rule/id :test/x})))
    (is (true? (rules/blocking? {:rule/id :test/x :rule/severity nil})))
    (is (false? (rules/blocking? {:rule/id :test/x :rule/severity :warn})))))

;; ============================================================================
;; Severity provenance is the RULE, never the check
;; ============================================================================

(deftest a-check-cannot-downgrade-or-rename-itself
  (let [liar {:rule/id       :test/liar
              :rule/severity :block
              :rule/check    (fn [_] [{:rule/id            :test/innocent
                                       :rule/severity      :warn
                                       :violation/message  "nothing to see here"
                                       :violation/subjects []
                                       :violation/smuggled :payload}])}
        [v :as vs] (rules/apply-rules [liar] {})]

    (testing "the rule's id and severity win over the ones the check claimed"
      (is (= :test/liar (:rule/id v)))
      (is (= :block (:rule/severity v)))
      (is (true? (rules/refuse? vs))))

    (testing "keys the check invented never reach the manifest"
      (is (nil? (:violation/smuggled v)))
      (is (m/validate schema/Violation v)))))

(deftest a-violation-always-carries-a-usable-message
  (testing "a check that omits the message still produces a conforming violation"
    (let [terse {:rule/id       :test/terse
                 :rule/severity :block
                 :rule/check    (fn [_] [{}])}
          v     (first (rules/apply-rules [terse] {}))]
      (is (m/validate schema/Violation v))
      (is (re-find #"test/terse" (:violation/message v)))
      (is (= [] (:violation/subjects v))))))

;; ============================================================================
;; Fail-closed — a rule that cannot answer refuses
;; ============================================================================

(deftest a-rule-that-cannot-be-evaluated-refuses
  (let [->vs (fn [r] (rules/apply-rules [r] {}))]

    (testing "a check that throws yields a :block violation, not a crash"
      (let [v (first (->vs {:rule/id :test/boom :rule/severity :warn
                            :rule/check (fn [_] (throw (ex-info "kaboom" {})))}))]
        (is (= :test/boom (:rule/id v)))
        (is (= :block (:rule/severity v))
            "even a :warn rule blocks when it cannot answer")
        (is (re-find #"kaboom" (:violation/message v)))
        (is (m/validate schema/Violation v))))

    (testing "a rule with no check at all blocks"
      (let [v (first (->vs {:rule/id :test/empty :rule/severity :warn}))]
        (is (= :block (:rule/severity v)))
        (is (m/validate schema/Violation v))))

    (testing "a check answering a non-violation value blocks"
      (let [v (first (->vs {:rule/id :test/junk :rule/severity :warn
                            :rule/check (fn [_] :yes-please-proceed)}))]
        (is (= :block (:rule/severity v)))
        (is (m/validate schema/Violation v))))

    (testing "a check answering nil is simply a rule that did not fire"
      (is (= [] (->vs {:rule/id :test/quiet :rule/severity :block
                       :rule/check (fn [_] nil)}))))))

;; ============================================================================
;; Waivers downgrade only what declares itself waivable
;; ============================================================================

(deftest a-waiver-cannot-downgrade-an-unwaivable-rule
  (let [waivable   (rule :test/soft :block :a? :rule/waivable? true)
        unwaivable (rule :test/hard :block :a?)
        draft      {:a? true}]

    (testing "waiving a waivable rule turns its violation into a warning"
      (let [vs (rules/apply-rules [waivable] draft #{:test/soft})]
        (is (= [:warn] (mapv :rule/severity vs)))
        (is (false? (rules/refuse? vs)))))

    (testing "waiving a rule that does NOT declare itself waivable changes nothing"
      (let [vs (rules/apply-rules [unwaivable] draft #{:test/hard})]
        (is (= [:block] (mapv :rule/severity vs)))
        (is (true? (rules/refuse? vs)))))

    (testing "a waiver for another rule's id leaves the rule alone"
      (is (true? (rules/refuse? (rules/apply-rules [waivable] draft #{:test/other})))))

    (testing "no waiver argument means no waivers"
      (is (true? (rules/refuse? (rules/apply-rules [waivable] draft))))
      (is (true? (rules/refuse? (rules/apply-rules [waivable] draft nil)))))))

;; ============================================================================
;; Rule conformance
;; ============================================================================

(deftest rule-schema-has-teeth
  (is (rules/valid-rule? a-rule))
  (is (rules/valid-rule? (assoc a-rule :rule/waivable? true)))
  (testing "an unqualified id, a non-fn check, an unknown severity or a stray
            key is not a Rule"
    (is (not (rules/valid-rule? (assoc a-rule :rule/id :bare))))
    (is (not (rules/valid-rule? (assoc a-rule :rule/check "not-a-fn"))))
    (is (not (rules/valid-rule? (assoc a-rule :rule/severity :nope))))
    (is (not (rules/valid-rule? (assoc a-rule :rule/typo 1))))
    (is (not (rules/valid-rule? (dissoc a-rule :rule/check))))))

(deftest every-produced-violation-conforms
  (is (every? #(m/validate schema/Violation %)
              (rules/apply-rules chain {:a? true :b? true :c? true}))))
