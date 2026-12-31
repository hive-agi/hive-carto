;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.rewrite-strict-containers-test
  "rewrite-source matches strictly: a list pattern never rewrites a vector
, while structural search stays lenient."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [hive-carto.carto-editing.rewrite :as rw]
            [hive-carto.cartography.structural-search :as ss]
            [rewrite-clj.zip :as z]))

(deftest list-pattern-skips-binding-vector
  (let [spec {:where {:pattern '(foo ?x)} :to '(funcall foo* ?x)}
        {:keys [source replacements]}
        (rw/rewrite-source "(let [foo 1] (foo 2))" spec)]
    (is (= 1 replacements))
    (is (= "(let [foo 1] (funcall foo* 2))" source))))

(deftest list-pattern-skips-let-vector-with-string
  (let [spec {:where {:pattern '(foo ?x)} :to '(funcall foo* ?x)}
        {:keys [source replacements]}
        (rw/rewrite-source "(let [foo \"/tmp/fallback\"] (foo foo))" spec)]
    (is (= 1 replacements))
    (is (str/includes? source "[foo \"/tmp/fallback\"]"))
    (is (str/includes? source "(funcall foo* foo)"))))

(deftest still-rewrites-calls-inside-anon-fn
  (let [spec {:where {:pattern '(foo ?x)} :to '(bar ?x)}
        {:keys [source replacements]}
        (rw/rewrite-source "(map #(inc (foo %)) xs)" spec)]
    (is (= 1 replacements))
    (is (= "(map #(inc (bar %)) xs)" source))))

(deftest anon-fn-node-is-not-a-list-match
  (let [spec {:where {:pattern '(foo ?x)} :to '(bar ?x)}
        {:keys [source replacements]}
        (rw/rewrite-source "(map #(foo %) xs)" spec)]
    (is (= 0 replacements))
    (is (= "(map #(foo %) xs)" source))))

(deftest vector-pattern-still-matches-vectors
  (let [spec {:where {:pattern '[foo ?x]} :to '[bar ?x]}
        {:keys [source replacements]}
        (rw/rewrite-source "(let [foo 1] (foo 2))" spec)]
    (is (= 1 replacements))
    (is (= "(let [bar 1] (foo 2))" source))))

(deftest search-stays-lenient-unless-strict
  (let [vec-zloc (z/of-string "[foo 1]")]
    (is (some? (ss/match-pattern '(foo ?x) vec-zloc)))
    (is (nil? (ss/match-pattern '(foo ?x) vec-zloc {:strict-containers? true})))
    (is (some? (ss/match-pattern '(foo ?x) (z/of-string "(foo 1)")
                                 {:strict-containers? true})))))
