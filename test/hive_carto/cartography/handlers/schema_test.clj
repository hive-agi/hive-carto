;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.schema-test
  "The `schema` command's EMPTY answer. Both collaborators are injected, so the
   whole projection is exercised without a store."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.handlers.schema :as sut]))

(def ^:private row
  ["=>" "demo.a/f" "(m/=> f [:=> [:cat :int] :int])"])

(defn- run-with [rows] (fn [_] {:success true :results rows}))
(defn- healthy [_] {:degraded? false :call-edges 60085 :snippets 17935})
(defn- unscanned [_] nil)

(defn- answer [run health params] (:text (sut/handle-schema* run health params)))
(defn- reason [text] (second (re-find #"\"reason\":\"([a-z-]+)\"" text)))

(deftest a-zero-is-qualified-by-what-the-index-can-support
  (testing "no satellite edges and no finalized scan: the zero is about the INDEX"
    (let [t (answer (run-with []) unscanned {:scope "s"})]
      (is (= "never-scanned" (reason t)))
      (is (str/includes? t "not about the code"))))
  (testing "indexed, but the whole :has-schema class is absent — the delta gate
            does not mint it, so this is still a statement about the index"
    (let [t (answer (run-with []) healthy {:scope "s"})]
      (is (= "satellite-edges-absent" (reason t)))
      (is (str/includes? t "full scan"))))
  (testing "the scope HAS contract edges, so an empty filtered answer is the one
            case that is genuinely about the code"
    (let [t (answer (run-with [row]) healthy {:scope "s" :qn "demo.a/nope"})]
      (is (= "uncontracted" (reason t)))
      (is (str/includes? t "uncontracted rather than missing")))))

(deftest a-non-empty-answer-claims-nothing-about-the-index
  (testing "a hit carries no :zero/reason at all — the qualifier is for zeros"
    (let [t (answer (run-with [row]) healthy {:scope "s" :qn "demo.a/f"})]
      (is (nil? (reason t)))
      (is (str/includes? t "\"count\":1"))
      (testing "and the subject is on the wire, JSON-escaped"
        (is (str/includes? t "demo.a\\/f"))))))

(deftest an-unavailable-probe-never-upgrades-the-claim
  ;; The dangerous direction is claiming :uncontracted — a statement about the
  ;; CODE — when the probe could not be consulted. Every degradation below must
  ;; land on an index-shaped reason instead.
  (testing "the two-arity call has no probe, so it cannot claim :uncontracted"
    (is (= "never-scanned" (reason (:text (sut/handle-schema* (run-with []) {:scope "s"}))))))
  (testing "a probe that throws is rescued, and degrades the same way"
    (let [boom (fn [_] (throw (ex-info "probe exploded" {})))]
      (is (= "never-scanned" (reason (answer (run-with []) boom {:scope "s"}))))))
  (testing "a failed datalog run is an ERROR, never a qualified zero"
    (let [failed (fn [_] {:success false :error "store down"})
          res    (sut/handle-schema* failed healthy {:scope "s"})]
      (is (str/includes? (:text res) "store down")))))

(def ^:private inferred-row
  ["=>" "demo.a/g"
   "(m/=> g [:=> {:provenance/kind :inferred-static} [:cat :any] :any])"])

(deftest a-row-says-who-wrote-its-contract
  (testing "an inferred contract is called out as PROVISIONAL on its row, without
            the caller parsing :text"
    (let [t (answer (run-with [inferred-row]) healthy {:scope "s"})]
      (is (str/includes? t "\"provenance\":\"inferred\""))
      (is (str/includes? t "\"provisional?\":true"))))
  (testing "a hand-written contract reads declared and is NOT provisional"
    (let [t (answer (run-with [row]) healthy {:scope "s"})]
      (is (str/includes? t "\"provenance\":\"declared\""))
      (is (not (str/includes? t "\"provisional?\":true"))))))

(deftest the-answer-counts-the-two-kinds-and-points-at-the-density-report
  (let [t (answer (run-with [row inferred-row inferred-row]) healthy {:scope "s"})]
    (is (str/includes? t "\"declared\":1"))
    (is (str/includes? t "\"inferred\":2"))
    (is (str/includes? t "contract density :with-inferable? true")))
  (testing "no inferred contract, no provisional hint"
    (let [t (answer (run-with [row]) healthy {:scope "s"})]
      (is (str/includes? t "\"inferred\":0"))
      (is (not (str/includes? t "with-inferable"))))))

(deftest zero-answer-is-pure-and-total
  (testing "the reason is machine-readable, so a caller need not parse prose"
    (is (= :never-scanned (:zero/reason (sut/zero-answer "" true nil))))
    (is (= :satellite-edges-absent (:zero/reason (sut/zero-answer "" true {:degraded? false}))))
    (is (= :uncontracted (:zero/reason (sut/zero-answer "" false {:degraded? false}))))
    (testing "a populated scope reads as :uncontracted even with health unknown —
              the satellites are proof enough that the class was minted"
      (is (= :uncontracted (:zero/reason (sut/zero-answer "" false nil))))))
  (testing "the subject is named when one was asked for, and omitted otherwise"
    (is (str/includes? (:hint (sut/zero-answer "demo.a/f" false nil)) "for demo.a/f"))
    (is (not (str/includes? (:hint (sut/zero-answer "" false nil)) " for ")))))
