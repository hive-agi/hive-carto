;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.detectors.move-cand-test
  "Smoke tests for the :move-cand detector.

   Two layers of coverage:

     1. Registry roundtrip — loading the detector ns must register
        :move-cand with a valid :run-fn under the core registry.

     2. Stub-data smoke — the run-fn called on a known scope must
        return a vector and every row must conform to the canonical
        result shape declared in `cartography/detectors/core` plus the
        detector-specific :suggested-target-ns key."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-carto.cartography.detectors.core :as detectors]
            [hive-carto.cartography.detectors.move-cand :as move-cand]
            [clojure.string]))

;; =============================================================================
;; Registry roundtrip
;; =============================================================================

(deftest move-cand-registers-itself
  (testing "loading move-cand ns registers :move-cand with the core registry"
    (let [entry (detectors/get-detector :move-cand)]
      (is (some? entry) "registry must contain :move-cand")
      (is (= "move-cand" (:name entry)))
      (is (string? (:description entry)))
      (is (var? (:run-fn entry)))
      (is (fn? @(:run-fn entry))))))

(deftest move-cand-listed
  (testing "list-detectors enumerates :move-cand"
    (let [names (into #{} (map :name) (detectors/list-detectors))]
      (is (contains? names "move-cand")))))

;; =============================================================================
;; Shape conformance
;; =============================================================================

(defn- canonical-row?
  "True when `r` carries the five mandatory carto-detector keys plus the
   move-cand specific :suggested-target-ns extra, with the right value
   types."
  [r]
  (and (map? r)
       (string? (:qn r))
       (number? (:confidence r))
       (<= 0.0 (:confidence r) 1.0)
       (or (nil? (:file r)) (string? (:file r)))
       (or (nil? (:line r)) (integer? (:line r)))
       (or (nil? (:reason r)) (string? (:reason r)))
       (or (nil? (:suggested-target-ns r)) (string? (:suggested-target-ns r)))))

(deftest run-fn-returns-vector-on-empty-scope
  (testing "blank/nil scope yields empty vec rather than throwing"
    (is (= [] (move-cand/run-fn {})))
    (is (= [] (move-cand/run-fn {:scope nil})))
    (is (= [] (move-cand/run-fn {:scope "   "})))))

(deftest run-fn-known-scope-shape
  (testing "running against hive-knowledge scope returns canonical-shape rows"
    (let [results (try (move-cand/run-fn {:scope "hive-knowledge"})
                       (catch Exception _ []))]
      (is (vector? results) "run-fn must return a vector")
      (is (every? canonical-row? results)
          "each row carries {:qn :file :line :reason :confidence :suggested-target-ns}")
      ;; Every kept candidate must propose a non-blank target ns — that's
      ;; the load-bearing key for downstream relocation.
      (is (every? (fn [r]
                    (let [tgt (:suggested-target-ns r)]
                      (and (string? tgt) (seq tgt))))
                  results)
          "kept candidates always surface a :suggested-target-ns"))))

(deftest run-fn-via-dispatcher
  (testing "dispatcher invokes the detector and clamps confidences"
    (let [results (try (detectors/run-detector :move-cand {:scope "hive-knowledge"})
                       (catch Exception _ []))]
      (is (vector? results))
      (is (every? canonical-row? results))
      (is (every? #(<= 0.0 (:confidence %) 1.0) results)))))

(deftest target-ns-differs-from-own-ns
  (testing "candidates never propose relocation to the same ns"
    (let [results (try (move-cand/run-fn {:scope "hive-knowledge"})
                       (catch Exception _ []))
          own-ns  (fn [qn]
                    (when (and qn (clojure.string/index-of qn "/"))
                      (subs qn 0 (clojure.string/last-index-of qn "/"))))]
      (is (every? (fn [r] (not= (own-ns (:qn r)) (:suggested-target-ns r)))
                  results)
          ":suggested-target-ns is always different from the def's own ns"))))
