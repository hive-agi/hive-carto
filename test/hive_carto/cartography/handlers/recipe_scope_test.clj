;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.recipe-scope-test
  "Regression for an earlier bug report (CARTO-RECIPE-CWD-WALK):
   handle-recipe must route path selection through
   cartography.search-paths/resolve-search-paths — honouring :scope/:directory
   and REFUSING the old `(collect-clj-files [\".\"])` server-cwd walk."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.handlers.recipes :as recipes]
            ;; registers the EDN recipe eq-nil-to-nil-pred at ns load
            [hive-carto.cartography.recipes.builtin]))

(defn- parse-result
  "Unwrap the text-result/error-result envelope: {:type \"text\" :text <json>}."
  [r]
  (when-let [t (:text r)]
    (json/read-str t :key-fn keyword)))

(def ^:private matching-src
  "(ns demo.sample)\n(defn check [x] (= nil x))\n")

(defn- tmp-project!
  "Materialise a throwaway project root: <root>/src/demo/sample.clj carries a
   recipe match; <root>/stray.clj carries another one OUTSIDE every source
   root. Returns the absolute root path."
  []
  (let [root (.toFile (java.nio.file.Files/createTempDirectory
                       "recipe-scope-"
                       (make-array java.nio.file.attribute.FileAttribute 0)))
        src  (java.io.File. root "src/demo")]
    (.mkdirs src)
    (spit (java.io.File. src "sample.clj") matching-src)
    (spit (java.io.File. root "stray.clj") matching-src)
    (.getAbsolutePath root)))

(deftest scope-less-recipe-refuses-instead-of-walking-cwd
  (testing "no :file/:paths/:scope — a loud refusal, never a server-cwd file-seq"
    (let [r (parse-result (recipes/handle-recipe {:recipe "eq-nil-to-nil-pred"}))]
      (is (string? (:error r)))
      (is (str/includes? (str (:error r)) "refusing to walk the server working"))
      (is (nil? (:files-scanned r)) "no scan may happen on a refusal"))))

(deftest scope-resolves-to-the-projects-source-roots
  (let [root (tmp-project!)
        r    (parse-result (recipes/handle-recipe {:recipe "eq-nil-to-nil-pred"
                                                   :scope root}))]
    (testing ":scope bounds the walk to the project's source roots"
      (is (nil? (:error r)))
      (is (= 1 (:files-scanned r))
          "src/demo/sample.clj only — stray.clj sits outside src/")
      (is (>= (:matches r) 1) "(= nil x) under src/ should match (= nil ?x)"))))

(deftest directory-is-accepted-as-a-scope-alias
  (let [root (tmp-project!)
        r    (parse-result (recipes/handle-recipe {:recipe "eq-nil-to-nil-pred"
                                                   :directory root}))]
    (is (nil? (:error r)))
    (is (= 1 (:files-scanned r)))
    (is (>= (:matches r) 1))))

(deftest explicit-file-and-paths-still-win-over-scope
  (let [root (tmp-project!)
        f    (str root "/stray.clj")]
    (testing ":file is a single-file walk"
      (let [r (parse-result (recipes/handle-recipe {:recipe "eq-nil-to-nil-pred"
                                                    :file f}))]
        (is (nil? (:error r)))
        (is (= 1 (:files-scanned r)))
        (is (>= (:matches r) 1))))
    (testing ":paths is honoured verbatim"
      (let [r (parse-result (recipes/handle-recipe {:recipe "eq-nil-to-nil-pred"
                                                    :paths [f]}))]
        (is (nil? (:error r)))
        (is (= 1 (:files-scanned r)))
        (is (>= (:matches r) 1))))))
