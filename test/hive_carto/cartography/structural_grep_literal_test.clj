;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.structural-grep-literal-test
  "Regression coverage for literal structural-name searches. Clojure predicate
   names commonly end in `?`, which must never silently turn into a wildcard."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.structural-grep :as grep]))

(def ^:private crypto-source
  (str "(ns fixture.crypto)\n"
       "(defn- byte-array? [x] (= (class x) (Class/forName \"[B\")))\n"
       "(defn- byte-arrayX [x] x)\n"
       "(defn byte-array-public? [x] x)\n"))

(defn- names
  [filters]
  (mapv :name (grep/search-source crypto-source filters)))

(deftest private-predicate-name-is-literal-by-default
  (testing "a raw Clojure predicate name finds its private defn- exactly"
    (is (= ["byte-array?"]
           (names {:form-type :defn-
                   :name-pattern "byte-array?"}))))
  (testing "the literal question mark does not widen to same-prefix names"
    (is (not (some #{"byte-arrayX"}
                   (names {:form-type :defn-
                           :name-pattern "byte-array?"}))))))

(deftest match-mode-makes-pattern-intent-explicit
  (testing "glob mode deliberately treats ? as one-character wildcard"
    (is (= #{"byte-array?" "byte-arrayX"}
           (set (names {:form-type :defn-
                        :name-pattern "byte-array?"
                        :match-mode :glob})))))
  (testing "regex mode accepts MCP string values and can quote predicate punctuation"
    (is (= ["byte-array?"]
           (names {:form-type :defn-
                   :name-pattern "^byte-array\\?$"
                   :match-mode "regex"}))))
  (testing "literal mode keeps glob characters literal when requested explicitly"
    (is (= []
           (names {:form-type :defn-
                   :name-pattern "byte-array*"
                   :match-mode :literal})))))
