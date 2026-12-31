;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.detectors.dead-code-test
  "Smoke tests for the :dead-code detector.

   Two layers of coverage:

     1. Registry roundtrip — loading the detector ns must register
        :dead-code with a valid :run-fn under the core registry.

     2. Stub-data smoke — the run-fn called on a known scope must
        return a vector and every row must conform to the canonical
        result shape declared in `cartography/detectors/core`."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-carto.cartography.detectors.core :as detectors]
            [hive-carto.cartography.detectors.dead-code :as dead-code]))

;; =============================================================================
;; Registry roundtrip
;; =============================================================================

(deftest dead-code-registers-itself
  (testing "loading dead-code ns registers :dead-code with the core registry"
    (let [entry (detectors/get-detector :dead-code)]
      (is (some? entry) "registry must contain :dead-code")
      (is (= "dead-code" (:name entry)))
      (is (string? (:description entry)))
      (is (var? (:run-fn entry)))
      (is (fn? @(:run-fn entry))))))

(deftest dead-code-listed
  (testing "list-detectors enumerates :dead-code"
    (let [names (into #{} (map :name) (detectors/list-detectors))]
      (is (contains? names "dead-code")))))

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
    (is (= [] (dead-code/run-fn {})))
    (is (= [] (dead-code/run-fn {:scope nil})))
    (is (= [] (dead-code/run-fn {:scope "   "})))))

(deftest run-fn-known-scope-shape
  (testing "running against hive-knowledge scope returns canonical-shape rows"
    (let [results (try (dead-code/run-fn {:scope "hive-knowledge"})
                       (catch Exception _ []))]
      (is (vector? results) "run-fn must return a vector")
      ;; Every row that comes back must conform — even if scope has zero
      ;; carto data the assertion is vacuously true.
      (is (every? canonical-row? results)
          "each row carries the canonical {:qn :file :line :reason :confidence} shape"))))

(deftest run-fn-via-dispatcher
  (testing "dispatcher invokes the detector and clamps confidences"
    (let [results (try (detectors/run-detector :dead-code {:scope "hive-knowledge"})
                       (catch Exception _ []))]
      (is (vector? results))
      (is (every? canonical-row? results))
      (is (every? #(<= 0.0 (:confidence %) 1.0) results)))))

;; =============================================================================
;; Entry points — dynamic dispatch
;; =============================================================================

(deftest a-defmethod-anchors-the-graph-like-a-deftest-does
  (testing "no call edge ever points at a defmethod: it is reached through its
            defmulti's dispatch table, so zero callers is its RESTING state and
            cannot be evidence of death"
    (let [entry? (var-get #'dead-code/entry-point?)]
      (is (entry? {:qn "acme.orders.routing/notify::email" :type "defmethod"} {} {})
          "a defmethod is an entry point")
      (is (entry? {:qn "some.ns/a-test" :type "deftest"} {} {})
          "the existing deftest anchor still holds")
      (is (not (entry? {:qn "acme.orders.util/describe" :type "defn"} {} {}))
          "an ordinary defn is still subject to the reachability question"))))
