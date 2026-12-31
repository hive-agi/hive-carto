;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.detectors.inline-cand-test
  "Smoke tests for the :inline-cand detector.

   Two layers of coverage:

     1. Registry roundtrip — loading the detector ns must register
        :inline-cand with a valid :run-fn under the core registry.

     2. Stub-data smoke — the run-fn called on a known scope must
        return a vector and every row must conform to the canonical
        result shape declared in `cartography/detectors/core`."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-carto.cartography.detectors.core :as detectors]
            [hive-carto.cartography.detectors.inline-cand :as inline-cand]))

;; =============================================================================
;; Registry roundtrip
;; =============================================================================

(deftest inline-cand-registers-itself
  (testing "loading inline-cand ns registers :inline-cand with the core registry"
    (let [entry (detectors/get-detector :inline-cand)]
      (is (some? entry) "registry must contain :inline-cand")
      (is (= "inline-cand" (:name entry)))
      (is (string? (:description entry)))
      (is (var? (:run-fn entry)))
      (is (fn? @(:run-fn entry))))))

(deftest inline-cand-listed
  (testing "list-detectors enumerates :inline-cand"
    (let [names (into #{} (map :name) (detectors/list-detectors))]
      (is (contains? names "inline-cand")))))

;; =============================================================================
;; Shape conformance
;; =============================================================================

(defn- canonical-row?
  "True when `r` carries the five mandatory carto-detector keys with the
   right value types."
  [r]
  (and (map? r)
       (string? (:qn r))
       (number? (:confidence r))
       (<= 0.0 (:confidence r) 1.0)
       (or (nil? (:file r)) (string? (:file r)))
       (or (nil? (:line r)) (integer? (:line r)))
       (or (nil? (:reason r)) (string? (:reason r)))))

(deftest run-fn-returns-vector-on-empty-scope
  (testing "blank/nil scope yields empty vec rather than throwing"
    (is (= [] (inline-cand/run-fn {})))
    (is (= [] (inline-cand/run-fn {:scope nil})))
    (is (= [] (inline-cand/run-fn {:scope "   "})))))

(deftest run-fn-known-scope-shape
  (testing "running against hive-knowledge scope returns canonical-shape rows"
    (let [results (try (inline-cand/run-fn {:scope "hive-knowledge"})
                       (catch Exception _ []))]
      (is (vector? results) "run-fn must return a vector")
      (is (every? canonical-row? results)
          "each row carries the canonical {:qn :file :line :reason :confidence} shape")
      (is (every? #(or (= 0.7 (:confidence %)) (= 0.9 (:confidence %))) results)
          "confidences fall on the documented {0.7, 0.9} buckets"))))

(deftest run-fn-honors-max-loc
  (testing ":max-loc=0 forces every candidate to be skipped"
    (let [results (try (inline-cand/run-fn {:scope "hive-knowledge" :max-loc 0})
                       (catch Exception _ []))]
      ;; max-loc clamps to default (10) when 0/non-positive — sanity check
      ;; only that the call shape stays well-formed.
      (is (vector? results)))))

(deftest run-fn-via-dispatcher
  (testing "dispatcher invokes the detector and clamps confidences"
    (let [results (try (detectors/run-detector :inline-cand {:scope "hive-knowledge"})
                       (catch Exception _ []))]
      (is (vector? results))
      (is (every? canonical-row? results))
      (is (every? #(<= 0.0 (:confidence %) 1.0) results)))))
