;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.infer-test
  "Providing a function schema from OBSERVED calls, and refusing to when the
   observation cannot honestly support one."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.artisan.action-algebra.infer :as infer]
            [hive-dsl.result :as r]
            [clojure.string :as str]))

(defn subject-tally [xs] (reduce + 0 xs))
(defn subject-shout [s] (str/upper-case s))
(defn subject-varargs
  ([a] a)
  ([a b] (+ a b)))
(defn subject-throws [x] (if (neg? x) (throw (ex-info "nope" {})) x))

(deftest recording-observes-real-calls
  (let [res (infer/with-recording
              [#'subject-tally]
              (fn [] (dotimes [i 5] (subject-tally [i (inc i)]))))]
    (is (r/ok? res))
    (is (= 5 (count (get (:ok res) "hive-carto.artisan.action-algebra.infer-test/subject-tally"))))))

(deftest vars-are-restored-even-when-the-workload-throws
  (let [before subject-tally
        res (infer/with-recording
              [#'subject-tally]
              (fn [] (throw (ex-info "workload blew up" {}))))]
    (is (r/err? res))
    (is (= :infer/workload-threw (:error res)))
    (is (identical? before subject-tally)
        "a failed workload must never leave an instrumented image behind")
    (is (= 3 (subject-tally [1 2])) "and the var still works")))

(deftest a-throwing-call-is-not-evidence
  (let [res (infer/with-recording
              [#'subject-throws]
              (fn []
                (subject-throws 1)
                (subject-throws 2)
                (try (subject-throws -1) (catch Exception _ nil))))
        calls (get (:ok res) "hive-carto.artisan.action-algebra.infer-test/subject-throws")]
    (is (= 2 (count calls))
        "a call that threw widens the real domain beyond what was sampled")
    (is (identical? @#'subject-throws subject-throws))))

(deftest inference-provides-a-function-schema-from-values
  (let [calls [{:args [[1 2 3]] :ret 6} {:args [[4]] :ret 4}]
        res   (infer/infer-contract calls {:world-hash "w-1"})
        v     (:ok res)]
    (is (r/ok? res))
    (is (= [:=> [:cat [:vector :int]] :int] (:infer/schema v))
        "input is a :cat of the per-position provided schemas, output the ret")
    (is (= 2 (:infer/samples v)))
    (is (= :inferred-runtime (get-in v [:infer/provenance :provenance/kind])))
    (is (= 2 (get-in v [:infer/provenance :provenance/samples])))
    (is (= "w-1" (get-in v [:infer/provenance :provenance/world-hash])))))

(deftest inference-refuses-rather-than-guesses
  (testing "no observation, no contract"
    (let [res (infer/infer-contract [] {})]
      (is (r/err? res))
      (is (= :infer/abstain (:error res)))
      (is (= :no-calls (:reason res)))))

  (testing "one observed arity may not speak for a multi-arity domain"
    (let [res (infer/infer-contract [{:args [1] :ret 1} {:args [1 2] :ret 3}] {})]
      (is (r/err? res))
      (is (= :mixed-arity (:reason res)))
      (is (= [1 2] (:arities res))))))

(deftest observation-to-action-is-one-hop
  (let [calls {"demo/tally" [{:args [[1 2]] :ret 3} {:args [[5]] :ret 5}]
               "demo/mixed" [{:args [1] :ret 1} {:args [1 2] :ret 3}]
               "demo/silent" []}
        out   (infer/infer-actions calls {:world-hash "w-2"})
        act   (get-in out [:infer/actions "demo/tally"])]
    (is (= #{"demo/tally"} (set (keys (:infer/actions out)))))
    (is (= #{"demo/mixed" "demo/silent"} (set (keys (:infer/abstained out))))
        "what could not be inferred is reported, never silently dropped")
    (is (= :action/install-contract (:adt/variant act)))
    (is (= "demo/tally" (:qn act)))
    (is (= :inferred-runtime (get-in act [:provenance :provenance/kind])))
    (is (= :mixed-arity (get-in out [:infer/abstained "demo/mixed" :reason])))
    (is (= :no-calls (get-in out [:infer/abstained "demo/silent" :reason])))))

(deftest the-whole-loop-runs-from-observation-to-installable-intent
  (testing "observe real calls, provide a schema, get an Action ready to plan"
    (let [rec (infer/with-recording
                [#'subject-tally #'subject-shout]
                (fn []
                  (dotimes [i 8] (subject-tally [i (inc i) (+ 2 i)]))
                  (doseq [s ["ab" "cde"]] (subject-shout s))))
          out (infer/infer-actions (:ok rec) {:world-hash "w-3"})
          tally-qn "hive-carto.artisan.action-algebra.infer-test/subject-tally"
          shout-qn "hive-carto.artisan.action-algebra.infer-test/subject-shout"]
      (is (= 2 (count (:infer/actions out))))
      (is (= [:=> [:cat [:vector :int]] :int]
             (:schema (get-in out [:infer/actions tally-qn]))))
      (is (= [:=> [:cat :string] :string]
             (:schema (get-in out [:infer/actions shout-qn]))))
      (is (= 8 (get-in out [:infer/actions tally-qn :provenance :provenance/samples]))))))

(deftest arity-helpers-are-total
  (is (= 2 (infer/arity-of {:args [1 2] :ret nil})))
  (is (= 0 (infer/arity-of {:args [] :ret nil})))
  (is (= [1 2] (infer/observed-arities [{:args [1]} {:args [1 2]} {:args [9]}]))))
