;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.recipes.regex-literal-recipe-test
  "The regex-literal-to-named-predicate recipe as carto registers and runs it,
   and the one fact two libraries must agree on: the Java source each catalog
   id replaces (hive-shape's mirror vs hive-system.pattern.common's own)."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.recipes.builtin]
            [hive-carto.cartography.recipes.core :as registry]
            [hive-dsl.result :as r]))

(defn- soft [sym] (some-> (r/rescue nil (requiring-resolve sym)) deref))

(def ^:private scanner-present?
  (some? (soft 'hive-shape.rewrite.regex-literal/scan-file-for-regex-literals)))

(deftest the-recipe-is-registered-with-its-requires
  (if-not scanner-present?
    (is (nil? (registry/get-recipe "regex-literal-to-named-predicate"))
        "a hive-shape that predates the scanner leaves the recipe absent")
    (let [entry (registry/get-recipe "regex-literal-to-named-predicate")]
      (is (some? (:scan-fn entry)))
      (is (= {:string  {:ns "clojure.string" :as "str"}
              :text    {:ns "hive-system.text" :as "text"}
              :catalog {:ns "hive-system.pattern.common" :as "pc"}}
             (:require-by-kind entry))))))

(deftest the-recipe-runs-over-a-file
  (when scanner-present?
    (let [f (java.io.File/createTempFile "regex-recipe" ".clj")]
      (spit f "(ns acme.y)\n\n(defn f [x n]\n  (when (re-find #\"^v\" x) (re-matches #\"\\d+\" n)))\n")
      (let [ms (registry/run-recipe "regex-literal-to-named-predicate" {:file (str f)})
            by (into {} (map (juxt :old-body-str :suggestion)) ms)]
        (testing "a truth position is rewritten; the file has no clojure.string alias, so the kind asks for one"
          (is (= "(str/starts-with? x \"v\")" (:new-body (by "(re-find #\"^v\" x)"))))
          (is (= :string (:kind (by "(re-find #\"^v\" x)")))))
        (testing "the value of re-matches is returned: review, no body"
          (is (nil? (:new-body (by "(re-matches #\"\\d+\" n)")))))))))

(deftest the-catalog-mirror-agrees-with-hive-system
  (let [mirror  (soft 'hive-shape.rewrite.regex-literal/catalog-sources)
        catalog (soft 'hive-system.pattern.common/catalog)]
    (if (and mirror catalog)
      (is (= mirror
             (into {} (comp (filter (fn [[_ {:keys [replaces]}]]
                                      ;; ws-run is a separator, not a validator: not mirrored;
                                      ;; an entry that replaces no literal has nothing to mirror
                                      (and replaces (not= \[ (first replaces)))))
                            (map (fn [[id {:keys [replaces]}]] [replaces id])))
                   catalog)))
      (is true "one of the two libraries is absent on this classpath; nothing to pin"))))
