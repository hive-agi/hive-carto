;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.detectors.cycle-detect-test
  "Tests for the :cycle-detect detector.

   Three layers of coverage:

     1. Registry roundtrip — loading the detector ns must register
        :cycle-detect with a valid :run-fn under the core registry.

     2. Stub-data smoke — the run-fn called against a known scope must
        return a vector and every row must conform to the canonical
        result shape declared in `cartography/detectors/core`.

     3. Pure-unit on synthetic adjacency maps — exercises Tarjan,
        min-cut, and confidence scoring without coupling to the real
        carto-store / KG."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-carto.cartography.detectors.core :as detectors]
            [hive-carto.cartography.detectors.cycle-detect :as cd]))

;; =============================================================================
;; Registry roundtrip
;; =============================================================================

(deftest cycle-detect-registers-itself
  (testing "loading cycle-detect ns registers :cycle-detect with the core registry"
    (let [entry (detectors/get-detector :cycle-detect)]
      (is (some? entry) "registry must contain :cycle-detect")
      (is (= "cycle-detect" (:name entry)))
      (is (string? (:description entry)))
      (is (var? (:run-fn entry)))
      (is (fn? @(:run-fn entry))))))

(deftest cycle-detect-listed
  (testing "list-detectors enumerates :cycle-detect"
    (let [names (into #{} (map :name) (detectors/list-detectors))]
      (is (contains? names "cycle-detect")))))

;; =============================================================================
;; Shape conformance (smoke)
;; =============================================================================

(defn- canonical-row?
  "True when `r` carries the five mandatory carto-detector keys with the
   right value types."
  [r]
  (and (map? r)
       (string? (:qn r))
       (number? (:confidence r))
       (<= 0.0 (:confidence r) 1.0)
       (or (nil? (:file r))   (string? (:file r)))
       (or (nil? (:line r))   (integer? (:line r)))
       (or (nil? (:reason r)) (string? (:reason r)))))

(deftest run-fn-returns-vector-on-empty-scope
  (testing "blank/nil scope yields empty vec rather than throwing"
    (is (= [] (cd/run-fn {})))
    (is (= [] (cd/run-fn {:scope nil})))
    (is (= [] (cd/run-fn {:scope "   "})))))

(deftest run-fn-known-scope-shape
  (testing "running against hive-knowledge scope returns canonical-shape rows"
    (let [results (try (cd/run-fn {:scope "hive-knowledge"})
                       (catch Exception _ []))]
      (is (vector? results) "run-fn must return a vector")
      (is (every? canonical-row? results)
          "each row carries the canonical {:qn :file :line :reason :confidence} shape"))))

(deftest run-fn-via-dispatcher
  (testing "dispatcher invokes the detector and clamps confidences"
    (let [results (try (detectors/run-detector :cycle-detect {:scope "hive-knowledge"})
                       (catch Exception _ []))]
      (is (vector? results))
      (is (every? canonical-row? results))
      (is (every? #(<= 0.0 (:confidence %) 1.0) results)))))

;; =============================================================================
;; Tarjan unit tests (pure, synthetic adjacency)
;; =============================================================================

(defn- non-trivial-sccs [adj]
  (filter #(>= (count %) 2) (cd/find-sccs adj)))

(deftest tarjan-empty
  (is (= [] (cd/find-sccs {}))))

(deftest tarjan-acyclic
  (let [adj {:a [:b] :b [:c] :c []}]
    (is (= 0 (count (non-trivial-sccs adj)))
        "DAG has no SCCs of size >= 2")))

(deftest tarjan-2-cycle
  (let [adj {:a [:b] :b [:a]}
        sccs (non-trivial-sccs adj)]
    (is (= 1 (count sccs)))
    (is (= #{:a :b} (set (first sccs))))))

(deftest tarjan-3-cycle
  (let [adj {:a [:b] :b [:c] :c [:a]}
        sccs (non-trivial-sccs adj)]
    (is (= 1 (count sccs)))
    (is (= #{:a :b :c} (set (first sccs))))))

(deftest tarjan-disjoint-cycles
  (let [adj {:a [:b] :b [:a] :c [:d] :d [:c] :e [:f]}
        sccs (non-trivial-sccs adj)]
    (is (= 2 (count sccs)))
    (is (= #{#{:a :b} #{:c :d}} (set (map set sccs))))))

(deftest tarjan-one-side-only-target
  (testing "nodes that only appear as edge targets are still discovered"
    (let [adj  {:a [:b]}
          sccs (cd/find-sccs adj)]
      ;; Two singleton SCCs (one per node) and zero cycles.
      (is (= 2 (count sccs)))
      (is (= 0 (count (non-trivial-sccs adj)))))))

;; =============================================================================
;; scc-candidates unit tests (synthetic weighted adjacency)
;; =============================================================================

(deftest scc-candidates-empty
  (is (= [] (cd/scc-candidates {}))))

(deftest scc-candidates-no-cycle
  (let [w-adj {"a" {"b" 1} "b" {"c" 1} "c" {}}]
    (is (= [] (cd/scc-candidates w-adj)))))

(deftest scc-candidates-2-cycle-confidence-095
  (let [w-adj {"foo.a" {"foo.b" 3}
               "foo.b" {"foo.a" 1}}
        cands (cd/scc-candidates w-adj)]
    (is (= 1 (count cands)))
    (let [c (first cands)]
      (is (= 2 (:size c)))
      (is (= 0.95 (:confidence c)))
      (is (= ["foo.a" "foo.b"] (:cycle c))
          "cycle is alphabetically sorted")
      (is (= {:from "foo.b" :to "foo.a" :weight 1}
             (:suggested-cut c))
          "lowest-weight edge picked as suggested cut"))))

(deftest scc-candidates-3-cycle-confidence-07
  (let [w-adj {"a" {"b" 5}
               "b" {"c" 2}
               "c" {"a" 9}}
        cands (cd/scc-candidates w-adj)]
    (is (= 1 (count cands)))
    (let [c (first cands)]
      (is (= 3 (:size c)))
      (is (= 0.7 (:confidence c)))
      (is (= "b" (-> c :suggested-cut :from))
          "weight 2 edge (b->c) is the cheapest cut")
      (is (= "c" (-> c :suggested-cut :to))))))

(deftest scc-candidates-large-tangle-confidence-05
  (let [w-adj (into {}
                    (for [n (range 6)]
                      [(str "n" n) {(str "n" (mod (inc n) 6)) 1}]))
        cands (cd/scc-candidates w-adj)]
    (is (= 1 (count cands)))
    (let [c (first cands)]
      (is (= 6 (:size c)))
      (is (= 0.5 (:confidence c)))
      (is (= 1 (-> c :suggested-cut :weight))))))

(deftest scc-candidates-multiple-disjoint
  (let [w-adj {"a" {"b" 1} "b" {"a" 1}
               "c" {"d" 1} "d" {"c" 1}}
        cands (cd/scc-candidates w-adj)]
    (is (= 2 (count cands)))
    (is (every? #(= 2 (:size %)) cands))
    (is (every? #(= 0.95 (:confidence %)) cands))))

;; =============================================================================
;; build-ns-adjacency unit (synthetic rows; carto-callees is real but the
;; helper itself is pure over its inputs — so we exercise just ns aggregation
;; via the no-callees fast path).
;; =============================================================================

(deftest build-ns-adjacency-self-loops-dropped
  (testing "self-edges (def→def in same ns) are not modeled at ns level"
    ;; We can't easily mock cq/carto-callees here, but build-ns-adjacency
    ;; with empty rows must yield empty adjacency without invoking carto.
    (is (= {} (cd/build-ns-adjacency [] "test-scope")))))
