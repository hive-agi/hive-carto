;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.test-support.carto-isolation-test
  "The index guard is itself a gate, so it gets its own gate.

   `index-populated?` exists because `host-available?` answered a DIFFERENT
   question — is a host on the classpath — and a cold JVM answers true to that
   with an empty index. Tests gated on the wrong question then fail on data that
   was never loaded.

   A guard that always skips is as useless as one that never does, so both
   directions are asserted here."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-carto.cartography.test-support.carto-isolation :as cis]))

;; Exercising the guard necessarily fires `skip-note!`, whose printed line is
;; the signal CI counts. A self-test must not inflate that count, so the shared
;; `skipped` atom is restored afterwards.
(def ^:private t "SELFTEST(not-a-real-skip)")

(use-fixtures :once
  (fn [f]
    (let [before @cis/skipped]
      (try (f)
           (finally (reset! cis/skipped before))))))

(deftest index-populated-answers-about-DATA-not-about-the-classpath
  (testing "rows present -> true"
    (is (true? (cis/index-populated? "any" (fn [_] [{:qn "a/b"}])))))
  (testing "the host can be present and the index EMPTY — that is false, and it
            is the case host-available? could not distinguish"
    (is (false? (cis/index-populated? "any" (fn [_] []))))
    (is (false? (cis/index-populated? "any" (fn [_] nil)))))
  (testing "a failing query is false, not an exception — an unreachable store
            cannot serve a test that needs rows either"
    (is (false? (cis/index-populated? "any" (fn [_] (throw (ex-info "no slot" {}))))))))

(deftest when-indexed-runs-or-skips-and-never-fabricates
  (testing "populated -> the body RUNS and its value is returned"
    (let [ran (atom false)]
      (is (= :ok (with-redefs [cis/index-populated? (fn [& _] true)]
                   (cis/when-indexed t "scope" (fn [] (reset! ran true) :ok)))))
      (is (true? @ran))))
  (testing "empty -> the body does NOT run, and the skip names the scope"
    (let [ran (atom false)]
      (with-redefs [cis/index-populated? (fn [& _] false)]
        (cis/when-indexed t "some-scope" (fn [] (reset! ran true))))
      (is (false? @ran) "the body must not run against an index with no rows")
      (is (some #{t} @cis/skipped) "the skip must be recorded for the CI count"))))

(deftest host-available-still-answers-the-classpath-question
  (testing "it is deliberately NOT widened to mean index-populated? —
            emit-isolation :carto needs the classpath question in order to
            substitute a store precisely WHEN there is no populated index"
    (is (boolean? (cis/host-available?)))))
