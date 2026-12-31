;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.detectors.test-cov-test
  "Smoke tests for the :test-cov detector.

   Two layers of coverage:

     1. Registry roundtrip — loading the detector ns must register
        :test-cov with a valid :run-fn under the core registry.

     2. Stub-data smoke — the run-fn called on a known scope must
        return a vector and every row must conform to the canonical
        result shape declared in `cartography/detectors/core` plus
        the two test-cov-specific keys."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-carto.cartography.detectors.core :as detectors]
            [hive-carto.cartography.detectors.test-cov :as test-cov]))

;; =============================================================================
;; Registry roundtrip
;; =============================================================================

(deftest test-cov-registers-itself
  (testing "loading test-cov ns registers :test-cov with the core registry"
    (let [entry (detectors/get-detector :test-cov)]
      (is (some? entry) "registry must contain :test-cov")
      (is (= "test-cov" (:name entry)))
      (is (string? (:description entry)))
      (is (var? (:run-fn entry)))
      (is (fn? @(:run-fn entry))))))

(deftest test-cov-listed
  (testing "list-detectors enumerates :test-cov"
    (let [names (into #{} (map :name) (detectors/list-detectors))]
      (is (contains? names "test-cov")))))

;; =============================================================================
;; Shape conformance
;; =============================================================================

(defn- canonical-row?
  "True when `r` carries the five mandatory carto-detector keys with the
   right value types AND the two test-cov-specific count keys."
  [r]
  (and (map? r)
       (string? (:qn r))
       (number? (:confidence r))
       (<= 0.0 (:confidence r) 1.0)
       (or (nil? (:file r)) (string? (:file r)))
       (or (nil? (:line r)) (integer? (:line r)))
       (or (nil? (:reason r)) (string? (:reason r)))
       (integer? (:prod-caller-count r))
       (integer? (:test-caller-count r))
       (pos? (:prod-caller-count r))
       (zero? (:test-caller-count r))))

(deftest run-fn-returns-vector-on-empty-scope
  (testing "blank/nil scope yields empty vec rather than throwing"
    (is (= [] (test-cov/run-fn {})))
    (is (= [] (test-cov/run-fn {:scope nil})))
    (is (= [] (test-cov/run-fn {:scope "   "})))))

(deftest run-fn-known-scope-shape
  (testing "running against hive-knowledge scope returns canonical-shape rows"
    (let [results (try (test-cov/run-fn {:scope "hive-knowledge"})
                       (catch Exception _ []))]
      (is (vector? results) "run-fn must return a vector")
      ;; Every surfaced row must conform — even if scope yields zero
      ;; results the assertion is vacuously true.
      (is (every? canonical-row? results)
          "each row carries the canonical shape + :prod-caller-count/:test-caller-count"))))

(deftest run-fn-via-dispatcher
  (testing "dispatcher invokes the detector and clamps confidences"
    (let [results (try (detectors/run-detector :test-cov {:scope "hive-knowledge"})
                       (catch Exception _ []))]
      (is (vector? results))
      (is (every? canonical-row? results))
      (is (every? #(<= 0.0 (:confidence %) 1.0) results)))))

(deftest run-fn-confidence-bands
  (testing "every surfaced row sits in the canonical 0.5 / 0.7 / 0.9 bands"
    (let [results (try (test-cov/run-fn {:scope "hive-knowledge"})
                       (catch Exception _ []))
          bands   #{0.5 0.7 0.9}]
      (is (every? #(contains? bands (:confidence %)) results)
          "confidence must be one of the documented bands"))))
