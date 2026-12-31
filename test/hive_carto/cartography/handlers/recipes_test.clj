;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.recipes-test
  "Regression for CARTO bug 20260504192757-5eaf7851: the `recipe` handler must
   dispatch EDN-defined (:match-only) recipes through recipes.core/run-recipe
   instead of calling a nil :scan-fn (which NPE'd with 'this.scan_fn is null')."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.data.json :as json]
            [hive-carto.cartography.handlers.recipes :as recipes]
            [hive-carto.cartography.recipes.core :as registry]
            ;; loads builtins + EDN recipes (eq-nil-to-nil-pred) at ns load
            [hive-carto.cartography.recipes.builtin]))

(defn- tmp-clj!
  "Write `body` to a fresh temp .clj file; return its absolute path."
  [body]
  (let [f (java.io.File/createTempFile "recipe-dispatch" ".clj")]
    (.deleteOnExit f)
    (spit f body)
    (.getAbsolutePath f)))

(def ^:private edn-recipe-target
  "(ns demo.sample)\n(defn check [x] (= nil x))\n")

(deftest edn-recipe-has-no-scan-fn
  (testing "the EDN recipe is registered :match-only — the exact NPE precondition"
    (let [entry (registry/get-recipe "eq-nil-to-nil-pred")]
      (is (some? entry))
      (is (nil? (:scan-fn entry)))
      (is (some? (:match entry))))))

(deftest handle-recipe-dispatches-edn-recipe
  (testing "handle-recipe routes EDN recipes through run-recipe (no nil scan-fn NPE)"
    (let [tmp  (tmp-clj! edn-recipe-target)
          res  (recipes/handle-recipe {:recipe "eq-nil-to-nil-pred" :file tmp})
          body (json/read-str (:text res) :key-fn keyword)]
      (is (= "text" (:type res)))
      (is (nil? (:error body)) "must be a success payload, not an error-result")
      (is (= "recipe" (:command body)))
      (is (= 1 (:files-scanned body)))
      (is (vector? (:results body)))
      (is (>= (:matches body) 1) "(= nil x) should match (= nil ?x)"))))
