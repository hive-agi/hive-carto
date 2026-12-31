;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.suggest.e2e-integration-test
  "End-to-end contract test: suggest-extraction → extract-namespace preview.

   suggest-extraction produces candidates `{:qns :metrics :target-ns}`.
   extract-namespace consumes `{:source-qns :target-ns ...}` and returns a
   CartoPatch. This test pipes the two without any KG dependency by
   driving suggest with reify-stubbed protocol impls (the
   `:clusterer-impl/:scorer-impl/:ranker-impl/:namer-impl` escape hatch)
   and feeding the top candidate into extract-namespace with
   `:source-file` to bypass KG resolution.

   Catches contract drift between the two composites — e.g. a key rename
   on suggest's output that extract-namespace silently ignores."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.artisan.carto.suggest.core :as suggest]
            [hive-carto.artisan.carto.suggest.protocols :as p]
            [hive-carto.carto-editing.composites :as composites]
            [hive-carto.carto-editing.patch :as patch])
  (:import (java.nio.file Files)
           (java.nio.file.attribute FileAttribute)))

;;; ============================================================================
;;; Fixture
;;; ============================================================================

(def fixture-source
  "Two pure functions in one ns. Suggest stubs cluster these together; the
   extract pipeline must produce create/insert/delete patches for both."
  "(ns e2e.fixture)\n
(defn alpha [x] (inc x))\n
(defn beta [y] (* 2 y))\n")

(defn- write-fixture-file!
  "Write fixture-source to a tmp .clj file and return its absolute path."
  []
  (let [tmp (Files/createTempFile "e2e-suggest-" ".clj"
                                  (into-array FileAttribute []))]
    (spit (.toString tmp) fixture-source)
    (.toString tmp)))

;;; ============================================================================
;;; Stubs (one per IClusterer / IClusterScorer / IClusterRanker / INameSuggester)
;;; ============================================================================

(defn- make-stubs
  "Build a {:clusterer/:scorer/:ranker/:namer} impl map driving suggest
   to a single deterministic candidate over the two fixture qns."
  []
  {:clusterer (reify p/IGraphClusterer
                (cluster [_ _ _]
                  [#{"e2e.fixture/alpha" "e2e.fixture/beta"}]))
   :scorer    (reify p/IClusterScorer
                (score [_ _ _]
                  {:cohesion 0.9 :coupling 0.1 :size 2}))
   :ranker    (reify p/IClusterRanker
                (rank [_ scored _] scored))
   :namer     (reify p/INameSuggester
                (suggest-name [_ _ _] "e2e.target"))})

;;; ============================================================================
;;; Tests
;;; ============================================================================

(deftest suggest-then-extract-preview-contract
  (testing "suggest produces a candidate of the expected shape"
    (let [{:keys [clusterer scorer ranker namer]} (make-stubs)
          result (suggest/suggest-extraction
                  {:ns "e2e.fixture"
                   :clusterer-impl clusterer
                   :scorer-impl    scorer
                   :ranker-impl    ranker
                   :namer-impl     namer})]
      (is (vector? result) "suggest returns a vec on success")
      (is (not (:error result)) "no error sentinel")
      (is (= 1 (count result)) "exactly one stubbed candidate")
      (let [top (first result)]
        (is (= #{"e2e.fixture/alpha" "e2e.fixture/beta"} (:qns top))
            ":qns carries the cluster set")
        (is (map? (:metrics top))    ":metrics is the scorer's output map")
        (is (= "e2e.target" (:target-ns top))
            ":target-ns is the namer's output"))))

  (testing "feeding the top candidate into extract-namespace yields a CartoPatch"
    (let [{:keys [clusterer scorer ranker namer]} (make-stubs)
          source-file (write-fixture-file!)
          [candidate] (suggest/suggest-extraction
                       {:ns "e2e.fixture"
                        :clusterer-impl clusterer
                        :scorer-impl    scorer
                        :ranker-impl    ranker
                        :namer-impl     namer})
          patch (composites/extract-namespace
                 {:source-qns  (vec (:qns candidate))
                  :target-ns   (:target-ns candidate)
                  :source-file source-file
                  :target-file "/tmp/e2e-target.clj"
                  :scope       "hive-knowledge"})]
      (is (not (:error patch))
          "extract-namespace accepts suggest's candidate without contract error")
      (let [ops      (patch/flatten-patch patch)
            variants (into #{} (map :adt/variant) ops)]
        (is (contains? variants :patch/create-file)
            "creates the target file")
        (is (contains? variants :patch/insert-form)
            "inserts at least one moved form into target")
        (is (contains? variants :patch/delete-form)
            "deletes the moved forms from source")))))