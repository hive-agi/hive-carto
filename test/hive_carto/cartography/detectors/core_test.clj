;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.detectors.core-test
  "Smoke tests for the carto detector registry + dispatcher.

   Verifies registry round-trip, run-fn invocation, dispatcher contract
   (clamping, filtering, sorting, capping), and the MCP handler facade."
  (:require [clojure.test :refer [deftest testing is use-fixtures]]
            [clojure.string :as str]
            [hive-carto.cartography.detectors.core :as detectors]
            [hive-carto.cartography.handlers.detectors :as h]))

;; =============================================================================
;; Fixture — wipe registry between tests (test-only helper)
;; =============================================================================

(use-fixtures :each
  (fn [f]
    ;; @#'detectors/detectors returns the atom; deref again for the map.
    (let [snapshot (deref @#'detectors/detectors)]
      (try
        (detectors/reset-registry!)
        (f)
        (finally
          ;; Restore prior registry state to keep cross-test isolation tight.
          (detectors/reset-registry!)
          (doseq [[k v] snapshot]
            (detectors/register! k v)))))))

;; =============================================================================
;; Stub detector
;; =============================================================================

(defn- stub-run-fn [{:keys [scope] :as _params}]
  [{:qn         "fake/foo"
    :file       "/tmp/fake.clj"
    :line       42
    :reason     "stub"
    :confidence 0.5
    :scope-seen scope}])

(defn- multi-result-run-fn [_params]
  [{:qn "a/x" :file "f" :line 1 :reason "low"  :confidence 0.1}
   {:qn "a/y" :file "f" :line 2 :reason "mid"  :confidence 0.6}
   {:qn "a/z" :file "f" :line 3 :reason "high" :confidence 0.9}
   {:qn "a/w" :file "f" :line 4 :reason "oob"  :confidence 1.5}  ;; clamped to 1.0
   {:qn ""    :file "f" :line 5 :reason "blank-qn" :confidence 0.7} ;; dropped
   "not-a-map"])  ;; dropped

;; =============================================================================
;; Registry tests
;; =============================================================================

(deftest register-and-list
  (testing "register! stores entry; list-detectors enumerates it"
    (detectors/register! :stub
                         {:description "stub for tests"
                          :run-fn      stub-run-fn})
    (let [listed (detectors/list-detectors)]
      (is (= 1 (count listed)))
      (is (= "stub" (-> listed first :name)))
      (is (= "stub for tests" (-> listed first :description))))))

(deftest register-rejects-non-fn-run-fn
  (testing "register! throws when :run-fn is not a function"
    (is (thrown? clojure.lang.ExceptionInfo
                 (detectors/register! :bad {:run-fn "not-a-fn"})))))

(deftest unregister-removes-entry
  (testing "unregister! removes the detector"
    (detectors/register! :stub {:run-fn stub-run-fn})
    (is (some? (detectors/get-detector :stub)))
    (detectors/unregister! :stub)
    (is (nil? (detectors/get-detector :stub)))))

;; =============================================================================
;; Dispatcher tests
;; =============================================================================

(deftest run-detector-invokes-run-fn
  (testing "run-detector returns normalized results from registered run-fn"
    (detectors/register! :stub {:run-fn stub-run-fn})
    (let [results (detectors/run-detector :stub {:scope "test-scope"})]
      (is (= 1 (count results)))
      (is (= "fake/foo" (-> results first :qn)))
      (is (= 0.5 (-> results first :confidence)))
      (is (= "test-scope" (-> results first :scope-seen))))))

(deftest run-detector-throws-on-unknown
  (testing "run-detector throws ex-info on unknown key"
    (is (thrown? clojure.lang.ExceptionInfo
                 (detectors/run-detector :missing {:scope "x"})))))

(deftest run-detector-clamps-and-filters
  (testing "out-of-range confidence is clamped; missing :qn entries dropped"
    (detectors/register! :multi {:run-fn multi-result-run-fn})
    (let [results (detectors/run-detector :multi {})]
      (is (= 4 (count results))   ;; 6 raw → drop blank-qn + non-map → 4 left
          "drops blank :qn entries and non-map values")
      (is (every? #(<= 0.0 (:confidence %) 1.0) results)
          "clamps confidence to [0,1]"))))

;; =============================================================================
;; MCP handler tests
;; =============================================================================

(deftest handle-detect-list-returns-text-result
  (testing "handle-carto-detect-list emits MCP text envelope"
    (detectors/register! :stub {:description "x" :run-fn stub-run-fn})
    (let [resp (h/handle-carto-detect-list {})]
      (is (= "text" (:type resp)))
      (is (string? (:text resp)))
      (is (str/includes? (:text resp) "\"stub\"")))))

(deftest handle-detect-runs-and-shapes-output
  (testing "handle-carto-detect dispatches and shapes the response"
    (detectors/register! :stub {:run-fn stub-run-fn})
    (let [resp (h/handle-carto-detect {:detector "stub" :scope "test-scope"})]
      (is (= "text" (:type resp)))
      (let [body (:text resp)]
        (is (str/includes? body "\"command\":\"carto_detect\""))
        (is (str/includes? body "\"detector\":\"stub\""))
        (is (str/includes? body "\"qn\":\"fake\\/foo\""))
        (is (str/includes? body "\"reason\":\"stub\""))))))

(deftest handle-detect-rejects-missing-detector
  (testing "handle-carto-detect surfaces a friendly error for unknown detector"
    (let [resp (h/handle-carto-detect {:detector "nope"})]
      (is (= "text" (:type resp)))
      (is (str/includes? (:text resp) "\"error\""))
      (is (str/includes? (:text resp) "Unknown detector")))))

(deftest handle-detect-rejects-blank-detector
  (testing "handle-carto-detect surfaces a friendly error when detector blank"
    (let [resp (h/handle-carto-detect {})]
      (is (str/includes? (:text resp) "Provide 'detector'")))))

(deftest handle-detect-applies-min-confidence
  (testing "min-confidence filters and limit caps; results sorted by confidence DESC"
    (detectors/register! :multi {:run-fn multi-result-run-fn})
    (let [resp (h/handle-carto-detect {:detector       "multi"
                                       :scope          "test-scope"
                                       :min-confidence 0.5
                                       :limit          2})
          body (:text resp)]
      ;; Below-threshold a/x (0.1) excluded; clamped a/w (1.0) wins; cap = 2.
      (is (str/includes? body "\"a\\/w\""))
      (is (str/includes? body "\"a\\/z\""))
      (is (not (str/includes? body "\"a\\/x\"")))
      (is (str/includes? body "\"count\":2")))))

;; =============================================================================
;; Footprint tests (Step 1 of background-analysis EPIC)
;; =============================================================================

(deftest footprint-defaults-to-empty-map-when-absent
  (testing "register! stores {} when :footprint absent (back-compat)"
    (detectors/register! :stub {:run-fn stub-run-fn})
    (is (= {} (detectors/detector-footprint :stub)))))

(deftest footprint-roundtrip
  (testing ":footprint is preserved through register! and exposed via accessor"
    (let [fp {:ns-pattern-honored? true
              :form-types          #{"defn"}
              :relations           #{:depends-on :implements}
              :params-keys         #{:scope :ns-pattern}}]
      (detectors/register! :stub {:run-fn stub-run-fn :footprint fp})
      (is (= fp (detectors/detector-footprint :stub))))))

(deftest footprint-rejects-non-map
  (testing "register! throws when :footprint is not a map"
    (is (thrown? clojure.lang.ExceptionInfo
                 (detectors/register! :bad
                                      {:run-fn stub-run-fn
                                       :footprint "not-a-map"})))))

(deftest footprint-surfaced-by-list-detectors
  (testing "list-detectors includes :footprint per entry"
    (detectors/register! :stub
                         {:run-fn stub-run-fn
                          :footprint {:relations #{:depends-on}}})
    (let [listed (detectors/list-detectors)]
      (is (= {:relations #{:depends-on}}
             (-> listed first :footprint))))))

(deftest cache-key-projects-params-by-footprint
  (testing "cache-key selects only :params-keys from supplied params"
    (detectors/register! :stub
                         {:run-fn stub-run-fn
                          :footprint {:params-keys #{:scope :ns-pattern}}})
    (let [[id projected] (detectors/cache-key
                          :stub
                          {:scope         "hive-mcp"
                           :ns-pattern    "hive-mcp.tools.*"
                           :limit         42        ;; ephemeral, NOT in cache key
                           :min-confidence 0.5})]   ;; ephemeral, NOT in cache key
      (is (= "stub" id))
      (is (= {:scope "hive-mcp" :ns-pattern "hive-mcp.tools.*"} projected)))))

(deftest cache-key-default-params-keys
  (testing "no :params-keys → default {:scope :ns-pattern}"
    (detectors/register! :stub {:run-fn stub-run-fn})
    (let [[id projected] (detectors/cache-key
                          :stub
                          {:scope "hive-mcp" :limit 100})]
      (is (= "stub" id))
      (is (= {:scope "hive-mcp"} projected)))))

(deftest cache-key-nil-when-detector-missing
  (testing "cache-key returns nil for unregistered detector (no spurious cache hits)"
    (is (nil? (detectors/cache-key :nope {:scope "x"})))))
