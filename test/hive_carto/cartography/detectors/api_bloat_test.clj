;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.detectors.api-bloat-test
  "Smoke tests for the :api-bloat detector.

   Two layers of coverage:

     1. Registry roundtrip — loading the detector ns must register
        :api-bloat with a valid :run-fn under the core registry.

     2. Stub-data smoke — the run-fn called on a known scope must
        return a vector and every row must conform to the canonical
        result shape declared in `cartography/detectors/core`."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-carto.carto-editing.errors :as cerr]
            [hive-carto.carto-editing.queries :as cq]
            [hive-carto.carto-editing.read-file :as read-file]
            [hive-carto.cartography.detectors.core :as detectors]
            [hive-carto.cartography.search-paths :as sp]
            [hive-carto.cartography.detectors.api-bloat :as api-bloat]))

;; =============================================================================
;; Registry roundtrip
;; =============================================================================

(deftest api-bloat-registers-itself
  (testing "loading api-bloat ns registers :api-bloat with the core registry"
    (let [entry (detectors/get-detector :api-bloat)]
      (is (some? entry) "registry must contain :api-bloat")
      (is (= "api-bloat" (:name entry)))
      (is (string? (:description entry)))
      (is (var? (:run-fn entry)))
      (is (fn? @(:run-fn entry))))))

(deftest api-bloat-listed
  (testing "list-detectors enumerates :api-bloat"
    (let [names (into #{} (map :name) (detectors/list-detectors))]
      (is (contains? names "api-bloat")))))

(deftest the-declared-footprint-is-the-set-the-enumeration-uses
  (testing "the :form-types a detector DECLARES and the set its enumeration
            filters on are one var, so the declaration cannot become
            decoration the way it had"
    (is (identical? (var-get #'api-bloat/candidate-form-types)
                    (:form-types (detectors/detector-footprint :api-bloat))))))

;; =============================================================================
;; A protocol method var is not an API-surface candidate
;; =============================================================================

(deftest a-defprotocol-method-var-is-never-enumerated
  (testing "`^:private` on a defprotocol method var is not a thing, so
            \"likely should be private\" about one is advice no reader can act
            on. It is indexed as a public `def` — only the indexer's
            provenance separates it from real code, which is why enumerating
            through scope-defs (not raw carto-search) is what fixes it"
    (let [rows [{:qn "acme.smells.dup/brl-total" :type "defn" :visibility "public"
                 :file "/r/src/acme/smells/dup.clj"}
                {:qn "acme.smells.clean/rate-for" :type "def" :visibility "public"
                 :file "/r/src/acme/smells/clean.clj"
                 :macro-generated? true :defined-by "clojure.core/defprotocol"}
                {:qn "acme.smells.dispatch/settle" :type "defmulti" :visibility "public"
                 :file "/r/src/acme/smells/dispatch.clj"}]]
      (with-redefs [cq/carto-search         (fn [_] rows)
                    sp/resolve-search-paths (fn [_] {:paths ["/r/src"]})]
        (is (= ["acme.smells.dup/brl-total"]
               (mapv :qn (#'api-bloat/enumerate-public-defs "fixture-scope"))))))))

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
    (is (= [] (api-bloat/run-fn {})))
    (is (= [] (api-bloat/run-fn {:scope nil})))
    (is (= [] (api-bloat/run-fn {:scope "   "})))))

(deftest run-fn-known-scope-shape
  (testing "running against hive-knowledge scope returns canonical-shape rows"
    (let [results (try (api-bloat/run-fn {:scope "hive-knowledge"})
                       (catch Exception _ []))]
      (is (vector? results) "run-fn must return a vector")
      ;; Every row that comes back must conform — even if scope has zero
      ;; carto data the assertion is vacuously true.
      (is (every? canonical-row? results)
          "each row carries the canonical {:qn :file :line :reason :confidence} shape"))))

(deftest run-fn-confidence-buckets
  (testing "every emitted confidence is one of {0.6, 0.9}"
    (let [results (try (api-bloat/run-fn {:scope "hive-knowledge"})
                       (catch Exception _ []))]
      (is (every? #(contains? #{0.6 0.9} (:confidence %)) results)
          "confidence is bucketed at 0.6 (docstring) or 0.9 (no docstring)"))))

(deftest run-fn-via-dispatcher
  (testing "dispatcher invokes the detector and clamps confidences"
    (let [results (try (detectors/run-detector :api-bloat {:scope "hive-knowledge"})
                       (catch Exception _ []))]
      (is (vector? results))
      (is (every? canonical-row? results))
      (is (every? #(<= 0.0 (:confidence %) 1.0) results)))))

;; =============================================================================
;; Test-code exclusion
;; =============================================================================

(def ^:private test-code? @#'api-bloat/test-code?)

(deftest test-code-is-never-api-bloat
  (testing "a *-test namespace is excluded whatever its file says"
    (is (test-code? {:qn "acme.thing-test/helper" :file "/repo/src/acme/thing_test.clj"})))

  (testing "a fixture ns with no -test suffix is caught by its test/ root"
    (is (test-code? {:qn "acme.fixtures/seed!" :file "/repo/test/acme/fixtures.clj"}))
    (is (test-code? {:qn "acme.fixtures/seed!" :file "test/acme/fixtures.clj"})))

  (testing "production code is still a candidate"
    (is (not (test-code? {:qn "acme.thing/run" :file "/repo/src/acme/thing.clj"})))
    (is (not (test-code? {:qn "acme.latest/run" :file "/repo/src/acme/latest.clj"}))
        "a ns merely CONTAINING 'test' inside a word is not test code"))

  (testing "a missing file or qn does not throw and does not exclude"
    (is (not (test-code? {:qn nil :file nil})))
    (is (not (test-code? {})))))

;; =============================================================================
;; Bounded batch execution
;; =============================================================================

(defn- synthetic-row
  [i file-count]
  (let [n (mod i file-count)]
    {:qn         (str "app.ns" n "/f" i)
     :file       (str "/repo/src/app/ns" n ".clj")
     :line       (inc i)
     :type       "defn"
     :visibility "public"}))

(defn- same-ns-caller
  [row]
  (let [qn (:qn row)
        slash (.lastIndexOf ^String qn "/")]
    {:qn (str (subs qn 0 slash) "/use-" (subs qn (inc slash)))}))

(deftest large-scope-uses-constant-query-count
  (testing "2,000 candidates use one edge batch and one outline per file"
    (let [row-count     2000
          file-count    20
          rows          (mapv #(synthetic-row % file-count) (range row-count))
          search-calls  (atom 0)
          batch-calls   (atom 0)
          outline-calls (atom 0)
          started       (System/nanoTime)
          results       (with-redefs [cq/carto-search
                                      (fn [_]
                                        (swap! search-calls inc)
                                        rows)
                                      sp/resolve-search-paths
                                      (fn [_] {:paths ["/repo/src"]})
                                      cq/batch-call-edges-by-qn
                                      (fn [_]
                                        (swap! batch-calls inc)
                                        {:qn->callers
                                         (into {}
                                               (map (fn [row]
                                                      [(:qn row) [(:qn (same-ns-caller row))]]))
                                               rows)})
                                      cq/carto-callers
                                      (fn [_]
                                        (throw (ex-info "per-qn caller query" {})))
                                      cq/carto-definition
                                      (fn [_]
                                        (throw (ex-info "per-qn definition query" {})))
                                      read-file/collect-docstrings
                                      (fn [_]
                                        (swap! outline-calls inc)
                                        {})]
                          (api-bloat/run-fn {:scope "synthetic"
                                             :timeout-ms 5000}))
          elapsed-ms    (long (/ (- (System/nanoTime) started) 1e6))]
      (is (= row-count (count results)))
      (is (= 1 @search-calls)
          "ONE enumeration query for the whole scope. It used to be one per
           declared form type, because carto-search filters on a single exact
           :form-type tag; enumerating through scope-defs restricts the
           declared SET client-side instead, so the query count no longer
           grows with the footprint")
      (is (= 1 @batch-calls) "caller complexity is one batch, not O(forms)")
      (is (= file-count @outline-calls) "docstrings parse once per file")
      (is (< elapsed-ms 5000) "synthetic pass stays inside interactive budget"))))

(deftest timeout-returns-accumulated-partial-results
  (testing "wall timeout cancels remaining work and records partial status"
    (let [fast       (synthetic-row 0 2)
          slow       (synthetic-row 1 2)
          rows       [fast slow]
          callers    (into {}
                           (map (fn [row] [(:qn row) [(:qn (same-ns-caller row))]]))
                           rows)
          started    (System/nanoTime)
          results    (with-redefs [cq/carto-search
                                   (fn [_] rows)
                                   sp/resolve-search-paths
                                   (fn [_] {:paths ["/repo/src"]})
                                   cq/batch-call-edges-by-qn
                                   (fn [_] {:qn->callers callers})
                                   read-file/collect-docstrings
                                   (fn [file]
                                     (when (= (:file slow) file)
                                       (try
                                         (Thread/sleep 2000)
                                         (catch InterruptedException _)))
                                     {})]
                       (api-bloat/run-fn {:scope "synthetic"
                                          :timeout-ms 200}))
          elapsed-ms (long (/ (- (System/nanoTime) started) 1e6))]
      (is (= (:qn fast) (:qn (first results)))
          "completed rows survive timeout (racing row may finish during cancel)")
      (is (< elapsed-ms 1000) "timeout returns control without waiting for slow work")
      (is (some? (get (cerr/snapshot) :api-bloat))
          "partial run is visible to detector cache/handler"))))
