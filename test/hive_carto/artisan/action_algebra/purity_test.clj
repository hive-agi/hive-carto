;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.purity-test
  "The purity gate on the inference path: recording INVOKES the subject, so an
   effectful subject — and a subject whose purity is merely UNKNOWN — is refused
   before anything is wrapped, loudly enough to stay a rankable abstention."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.artisan.action-algebra.infer :as infer]
            [hive-carto.artisan.action-algebra.purity :as purity]
            [hive-dsl.result :as r]
            [hive-carto.cartography.detectors.purity-taint :as pt]))

(def ^:private sink (atom []))

(defn subject-remember!
  "Effectful, sandboxed: mutates a test-local atom."
  [x]
  (swap! sink conj x))

(defn subject-read-file
  "Effectful. NEVER invoked by these tests — the gate refuses it first."
  [p]
  (slurp p))

(defn subject-double [x] (* 2 x))

(defn- subject-inner-effect!
  "Effectful, sandboxed. Reached only through `subject-outer`."
  [x]
  (reset! sink x))

(defn subject-outer
  "Names no impure root itself; reaches one through a project-local callee."
  [x]
  (subject-inner-effect! x))

(def ^:private qn-double
  "hive-carto.artisan.action-algebra.purity-test/subject-double")

(def ^:private qn-remember
  "hive-carto.artisan.action-algebra.purity-test/subject-remember!")

(defn- source-less-var
  "A var in this ns whose defining form cannot be located."
  [nm]
  (let [v (intern 'hive-carto.artisan.action-algebra.purity-test nm (fn [x] x))]
    (alter-meta! v #(dissoc % :file :line))
    v))

;; =============================================================================
;; The analysis — purity-taint's vocabulary over source-derived callees
;; =============================================================================

(deftest effect-set-reads-the-shared-impure-root-vocabulary
  (is (= #{:state} (:ok (purity/effect-set #'subject-remember!)))
      "swap! is a :state root")
  (is (= #{:io} (:ok (purity/effect-set #'subject-read-file)))
      "slurp is an :io root")
  (is (= #{} (:ok (purity/effect-set #'subject-double)))
      "a determined subject that reaches no root is an EMPTY set, not an error"))

(deftest unknown-is-not-pure
  (testing "no locatable source"
    (let [res (purity/effect-set (source-less-var 'purity-unknown-a))]
      (is (r/err? res))
      (is (= :purity/undetermined (:error res)))
      (is (= :source-unavailable (:reason res)))))

  (testing "not a var at all"
    (is (= :not-a-var (:reason (purity/effect-set "hive/not-a-var")))))

  (testing "a walk that could not finish"
    (is (= :budget-exhausted (:reason (purity/effect-set #'subject-double {:budget 0})))))

  (testing "every undetermined reason is declared"
    (is (every? purity/undetermined-reasons
                [:not-a-var :source-unavailable :budget-exhausted]))))

(deftest the-walk-stops-at-the-platform
  (is (purity/opaque-qn? "clojure.core/swap!"))
  (is (purity/opaque-qn? "java.io.File/exists"))
  (is (not (purity/opaque-qn? qn-double))))

(deftest the-walk-sees-through-a-project-local-hop
  (let [before @sink]
    (is (= #{:state} (:ok (purity/effect-set #'subject-outer)))
        "an effect one project-local callee away still taints the subject")
    (is (= :infer/effectful-subject
           (:error (infer/with-recording [#'subject-outer] (fn [] nil)))))
    (is (= before @sink) "a refused subject is never invoked")))

(deftest a-truncated-forward-walk-does-not-shrink-the-answer
  (let [qn      "hive-carto.artisan.action-algebra.infer/infer-contract"
        {:keys [index]} (purity/source-callee-index [#'infer/infer-contract] {})
        bfs     (get-in (pt/compute-effect-sets [qn] index) [qn :effects] #{})
        answer  (:ok (purity/effect-set #'infer/infer-contract))]
    (is (contains? answer :io)
        "a root the forward walk ran out of budget to reach still taints the subject")
    (is (every? answer bfs)
        "the answer is never smaller than the forward walk's own tags")))

(deftest defining-form-is-total
  (is (nil? (purity/defining-form (source-less-var 'purity-unknown-b))))
  (is (= 'defn (first (purity/defining-form #'subject-double)))))

;; =============================================================================
;; The gate — what may be wrapped, and what may not
;; =============================================================================

(deftest the-gate-reports-both-halves
  (let [g (infer/gate-vars [#'subject-double #'subject-remember!] {})]
    (is (= [#'subject-double] (:purity/allowed g)))
    (is (= #{qn-remember} (set (keys (:purity/refused g)))))
    (is (= :infer/effectful-subject (get-in g [:purity/refused qn-remember :error])))
    (is (= #{:state} (get-in g [:purity/refused qn-remember :effect-set])))))

(deftest an-effectful-subject-is-refused-before-anything-is-wrapped
  (let [before subject-remember!
        res    (infer/with-recording [#'subject-remember!] (fn [] nil))]
    (is (r/err? res))
    (is (= :infer/effectful-subject (:error res)))
    (is (= qn-remember (:qn res)))
    (is (= #{:state} (:effect-set res)))
    (is (identical? before subject-remember!)
        "a refused subject is never instrumented")))

(deftest an-unknown-subject-is-refused-with-a-distinguishable-reason
  (let [res (infer/with-recording [(source-less-var 'purity-unknown-c)] (fn [] nil))]
    (is (r/err? res))
    (is (= :infer/purity-unknown (:error res))
        "unknown carries its own error, never the effectful one")
    (is (= :source-unavailable (:reason res)))
    (is (not= :effectful (:reason res)))))

(deftest a-mixed-batch-wraps-nothing
  (let [before subject-double
        res    (infer/with-recording [#'subject-double #'subject-remember!]
                 (fn [] (subject-double 1)))]
    (is (= :infer/effectful-subject (:error res)))
    (is (= #{qn-remember} (set (keys (:refused res))))
        "every refusal rides along, not just the headline")
    (is (identical? before subject-double)
        "one refused subject stops the whole batch")))

(deftest a-pure-subject-flows-through-end-to-end
  (let [rec (infer/with-recording [#'subject-double]
              (fn [] (dotimes [i 4] (subject-double i))))
        out (infer/infer-actions (:ok rec) {:world-hash "purity-test"})]
    (is (r/ok? rec))
    (is (= 4 (count (get (:ok rec) qn-double))))
    (is (= [:=> [:cat :int] :int]
           (:schema (get-in out [:infer/actions qn-double]))))
    (is (empty? (:infer/abstained out)))))

;; =============================================================================
;; The escape hatch, and the abstention channel
;; =============================================================================

(deftest the-escape-hatch-is-explicit-and-off-by-default
  (testing "default refuses"
    (is (r/err? (infer/with-recording [#'subject-remember!] (fn [] nil)))))

  (testing ":allow-effects? true restores the unguarded behaviour"
    (reset! sink [])
    (let [res (infer/with-recording [#'subject-remember!]
                (fn [] (subject-remember! 1) (subject-remember! 2))
                {:allow-effects? true})]
      (is (r/ok? res))
      (is (= 2 (count (get (:ok res) qn-remember))))
      (is (= [1 2] @sink) "the effect really did happen")))

  (testing ":allow-effects? refuses nothing, not even the undeterminable"
    (let [g (infer/gate-vars [#'subject-remember! (source-less-var 'purity-unknown-d)]
                             {:allow-effects? true})]
      (is (empty? (:purity/refused g)))
      (is (= 2 (count (:purity/allowed g)))))))

(deftest the-analysis-is-replaceable
  (testing "an injected analysis decides the gate"
    (let [res (infer/with-recording [#'subject-double] (fn [] nil)
                {:effect-set-fn (fn [_] (r/ok #{:network}))})]
      (is (= :infer/effectful-subject (:error res)))
      (is (= #{:network} (:effect-set res)))))

  (testing "an answer that is neither ok nor err is not pure"
    (let [res (infer/with-recording [#'subject-double] (fn [] nil)
                {:effect-set-fn (fn [_] {:whatever true})})]
      (is (= :infer/purity-unknown (:error res)))
      (is (= :analysis-malformed (:reason res))))))

(deftest a-refusal-is-a-first-class-abstention
  (let [refused (:purity/refused (infer/gate-vars [#'subject-remember!] {}))
        out     (infer/infer-actions {"demo/tally" [{:args [[1 2]] :ret 3}]}
                                     {:refused refused :world-hash "w"})]
    (is (= #{"demo/tally"} (set (keys (:infer/actions out)))))
    (is (= :infer/effectful-subject (get-in out [:infer/abstained qn-remember :error])))
    (is (= :effectful (get-in out [:infer/abstained qn-remember :reason])))
    (is (= #{:state} (get-in out [:infer/abstained qn-remember :effect-set])))))

(deftest a-refusal-outranks-an-inference-for-the-same-qn
  (let [out (infer/infer-actions
             {"demo/x" [{:args [1] :ret 1}]}
             {:refused {"demo/x" {:error :infer/effectful-subject
                                  :qn "demo/x" :effect-set #{:io} :reason :effectful}}})]
    (is (empty? (:infer/actions out))
        "a gated subject may never be handed an installable contract")
    (is (= :effectful (get-in out [:infer/abstained "demo/x" :reason])))))
