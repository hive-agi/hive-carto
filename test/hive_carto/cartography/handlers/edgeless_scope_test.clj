;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.edgeless-scope-test
  "A scope with a complete form index and an empty edge layer answers every
   callers/callees query 0. That 0 must not read as 'nothing calls this'."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.handlers.scope-hint :as sh]))

(deftest an-edge-probe-names-the-edge-layer-not-the-form-index
  (testing "probing :edges reports relation edges, so the caller is not sent to re-scan forms"
    (let [msg (sh/blind-scope-hint {:hit-count 0 :scope "hive-mcp"
                                    :indexed? false :index-probe :edges})]
      (is (re-find #"NO indexed relation edges" msg))
      (is (re-find #"NOT that the relation is absent" msg))))

  (testing "probing :forms still reports forms"
    (is (re-find #"NO indexed forms"
                 (sh/blind-scope-hint {:hit-count 0 :scope "ghost"
                                       :indexed? false :index-probe :forms}))))

  (testing "an absent :index-probe defaults to forms, the pre-existing behaviour"
    (is (re-find #"NO indexed forms"
                 (sh/blind-scope-hint {:hit-count 0 :scope "ghost" :indexed? false})))))

(deftest the-hint-fires-only-on-a-known-empty-index
  (testing "a populated index says nothing — the 0 is then trustworthy"
    (is (nil? (sh/blind-scope-hint {:hit-count 0 :scope "hive-carto"
                                    :indexed? true :index-probe :edges}))))

  (testing "a non-zero hit says nothing"
    (is (nil? (sh/blind-scope-hint {:hit-count 3 :scope "hive-mcp"
                                    :indexed? false :index-probe :edges}))))

  (testing "an UNKNOWN index state says nothing rather than guessing"
    (is (nil? (sh/blind-scope-hint {:hit-count 0 :scope "hive-mcp" :index-probe :edges})))
    (is (nil? (sh/blind-scope-hint {:hit-count 0 :scope "hive-mcp"
                                    :indexed? nil :index-probe :edges}))
        "nil means the probe could not run; claiming 'no edges' would be the same lie")))

(deftest the-remedy-is-named
  (testing "the message tells the caller what to run, not merely that it failed"
    (is (re-find #"carto scan :scope hive-mcp"
                 (sh/blind-scope-hint {:hit-count 0 :scope "hive-mcp"
                                       :indexed? false :index-probe :edges})))))

(deftest index-state-is-surfaced-structurally-not-only-in-prose
  (testing "scope-report echoes which index was probed and what it found"
    (let [rep (sh/scope-report {:hit-count 0 :scope "hive-mcp" :scope-source :explicit
                                :indexed? false :index-probe :edges})]
      (is (= {:indexed? false :probe :edges} (:index rep))
          "a machine consumer must not have to regex the prose")
      (is (re-find #"relation edges" (:hint rep)))))

  (testing "blindness outranks pattern-mode advice"
    (let [rep (sh/scope-report {:hit-count 0 :scope "hive-mcp"
                                :scope-source :derived-from-cwd
                                :indexed? false :index-probe :edges})]
      (is (re-find #"NO indexed relation edges" (:hint rep)))))

  (testing "an unprobed state is absent from :index rather than defaulted"
    (let [rep (sh/scope-report {:hit-count 0 :scope "hive-mcp" :scope-source :explicit})]
      (is (nil? (:index rep))))))
