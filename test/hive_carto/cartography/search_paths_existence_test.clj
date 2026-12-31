;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.search-paths-existence-test
  "A structural search over a scope must not answer zero because it looked
   nowhere.

   `scope->project-dir` ends in an unconditional `<hive-root>/<project-id>`
   fallback, so any project the project-tree does not know resolves to a
   directory that is not there. The roots beneath it are equally imaginary,
   `expand-paths` finds no files, and every pattern reports zero hits —
   indistinguishable from a clean codebase.

   Filesystem only: no :carto slot is touched."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.search-paths :as sp]))

(deftest unresolvable-scope-errors-rather-than-searching-nowhere
  (let [r (sp/resolve-search-paths {:scope "no-such-project-please-do-not-create"})]
    (testing "an error, not an empty path list"
      (is (some? (:error r)))
      (is (nil? (:paths r))))
    (testing "the error names the roots it tried, so the cause is visible"
      (is (str/includes? (:error r) "no-such-project-please-do-not-create")))))

(deftest resolved-scope-yields-only-roots-that-exist
  (let [{:keys [paths error]} (sp/resolve-search-paths {:scope "hive-carto"})]
    (testing "this repo resolves"
      (is (nil? error))
      (is (seq paths)))
    (testing "and every root returned is a real directory"
      (is (every? #(.isDirectory (io/file (str %))) paths)))))

(deftest explicit-paths-are-the-callers-assertion-and-pass-through
  (testing ":paths is not existence-filtered — the caller stated it"
    (is (= {:paths ["/definitely/not/here"]}
           (sp/resolve-search-paths {:paths ["/definitely/not/here"]}))))
  (testing ":file likewise"
    (is (= {:paths ["/definitely/not/here.clj"]}
           (sp/resolve-search-paths {:file "/definitely/not/here.clj"})))))

(deftest bare-params-still-refuse-to-walk-the-cwd
  (let [r (sp/resolve-search-paths {})]
    (is (some? (:error r)))
    (is (nil? (:paths r)))))
