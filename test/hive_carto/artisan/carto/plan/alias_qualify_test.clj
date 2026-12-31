;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.plan.alias-qualify-test
  "Tests for qualify-sibling-refs-in-form-text — the SPLIT-NS-V2
   cross-cluster reference rewriter — and for form-text-visibility, the
   classifier extract-namespace / move-forms consult before deciding
   whether a moved form keeps its `^:private`."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.artisan.carto.plan.alias :as alias]))

(def two-cluster-aliases
  {"app.monolith/foo-helper" {:ns "app.monolith.foo" :as "foo"}
   "app.monolith/bar-helper" {:ns "app.monolith.bar" :as "bar"}})

(deftest qualify-rewrites-bare-sibling-refs
  (let [{:keys [form-text used-short-names]}
        (alias/qualify-sibling-refs-in-form-text
          "(defn caller [x] (foo-helper (bar-helper x)))"
          two-cluster-aliases)]
    (is (= "(defn caller [x] (foo/foo-helper (bar/bar-helper x)))" form-text))
    (is (= #{"foo-helper" "bar-helper"} used-short-names))))

(deftest qualify-leaves-already-namespaced-refs-alone
  (let [{:keys [form-text used-short-names]}
        (alias/qualify-sibling-refs-in-form-text
          "(defn caller [] (other/foo-helper 1))"
          two-cluster-aliases)]
    (is (= "(defn caller [] (other/foo-helper 1))" form-text))
    (is (empty? used-short-names)
        "qualified ref must not count as a sibling rewrite")))

(deftest qualify-empty-sibling-map-is-identity
  (let [src "(defn x [] (foo-helper))"
        {:keys [form-text used-short-names]}
        (alias/qualify-sibling-refs-in-form-text src {})]
    (is (= src form-text))
    (is (empty? used-short-names))))

(deftest qualify-ignores-non-sibling-symbols
  (let [{:keys [form-text used-short-names]}
        (alias/qualify-sibling-refs-in-form-text
          "(defn caller [x] (inc x))"
          two-cluster-aliases)]
    (is (= "(defn caller [x] (inc x))" form-text))
    (is (empty? used-short-names))))

(deftest qualify-tracks-only-used-shorts
  (let [{:keys [used-short-names]}
        (alias/qualify-sibling-refs-in-form-text
          "(defn caller [x] (foo-helper x))"
          two-cluster-aliases)]
    (is (= #{"foo-helper"} used-short-names)
        "bar-helper was not referenced so it must not be in used set")))

(deftest qualify-handles-repeated-refs
  (let [{:keys [used-short-names form-text]}
        (alias/qualify-sibling-refs-in-form-text
          "(defn caller [] (foo-helper (foo-helper)))"
          two-cluster-aliases)]
    (is (= "(defn caller [] (foo/foo-helper (foo/foo-helper)))" form-text))
    (is (= #{"foo-helper"} used-short-names))))

;; ---------------------------------------------------------------------------
;; form-text-visibility
;;
;; A wrong :public here is not a cosmetic miss: patch-build/resolved-form->
;; alias-patch feeds it straight into the :patch/alias-def visibility, so a
;; misread `^:private` form is REPUBLISHED AS PUBLIC by extract-namespace /
;; move-forms. Every case below must therefore be decided on the form's
;; head + name metadata, never on whether the BODY happens to be sexpr-able
;; and never on whether the harvested text happens to start at the paren.
;; ---------------------------------------------------------------------------

(deftest visibility-survives-leading-trivia
  (testing "form-text harvested with the preceding comment attached"
    (is (= :private (alias/form-text-visibility
                     ";; a harvested banner comment\n(defn ^:private helper [x] x)"))))
  (testing "form-text harvested with a leading blank line"
    (is (= :private (alias/form-text-visibility "\n(defn- helper [x] x)"))))
  (testing "form-text harvested with leading indentation"
    (is (= :private (alias/form-text-visibility "  (defn- helper [] 1)"))))
  (testing "leading trivia must not turn a public form private either"
    (is (= :public (alias/form-text-visibility ";; banner\n(defn helper [x] x)")))))

(deftest visibility-ignores-unsexprable-body
  (testing "auto-resolved ::alias/kw in the body"
    (is (= :private (alias/form-text-visibility
                     "(defn ^:private helper [x]\n  (get x ::alias/thing))"))))
  (testing "auto-resolved namespaced map in the body"
    (is (= :private (alias/form-text-visibility
                     "(defn ^:private helper [] #::alias{:a 1})"))))
  (testing "reader conditional in the body"
    (is (= :private (alias/form-text-visibility
                     "(defn ^:private helper [x]\n  #?(:clj (inc x) :cljs (dec x)))"))))
  (testing "splicing reader conditional in the body"
    (is (= :private (alias/form-text-visibility
                     "(defn ^:private helper [] #?@(:clj [1] :cljs [2]))"))))
  (testing "unknown tagged literal in the body"
    (is (= :private (alias/form-text-visibility
                     "(defn ^:private helper [] #foo/bar {:a 1})")))))

(deftest visibility-reads-head-and-name-metadata
  (testing "private by head"
    (is (= :private (alias/form-text-visibility "(defn- foo [x] x)")))
    (is (= :private (alias/form-text-visibility "(defmacro- m [] 1)"))))
  (testing "private by name metadata, every spelling"
    (is (= :private (alias/form-text-visibility "(def ^:private colors {})")))
    (is (= :private (alias/form-text-visibility "(def ^{:private true} x 1)")))
    (is (= :private (alias/form-text-visibility "(def #^:private x 1)")))
    (is (= :private (alias/form-text-visibility "(defn ^:private ^:no-doc f [] 1)")))
    (is (= :private (alias/form-text-visibility "(defmulti ^:private mm :k)"))))
  (testing "public"
    (is (= :public (alias/form-text-visibility "(defn foo [x] x)")))
    (is (= :public (alias/form-text-visibility "(def colors {})")))
    (is (= :public (alias/form-text-visibility "(defmulti mm :k)"))))
  (testing "^:private inside the body is not the var's visibility"
    (is (= :public (alias/form-text-visibility
                    "(defn foo [] (let [^:private x 1] x))"))))
  (testing "non-def forms are public"
    (is (= :public (alias/form-text-visibility "(comment (defn- x []))")))
    (is (= :public (alias/form-text-visibility "(+ 1 2)")))))

(deftest visibility-is-total
  (testing "never throws, always one of the two verdicts"
    (doseq [in [nil 42 :kw "" "   " "(" "((" "(defn" "#_" ";; only a comment"
                "(defn ^:private" "]]]" "(s/def ^:private ::k int?)"]]
      (is (contains? #{:public :private} (alias/form-text-visibility in))
          (pr-str in)))))
