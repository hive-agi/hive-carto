;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.recipes.try-catch-apply-trifecta-test
  "Apply-phase trifecta for the `try-catch-to-hive-dsl` recipe.

   Existing scan-phase tests live elsewhere; this file pins the FILE
   MUTATION step. The recent E2E run (2026-05-04) revealed that the
   CartoApplicator was using `splice-form-at` (top-level replace) when
   the scanner emits inner-sexp positions, dropping the enclosing
   `(defn ...)` wrapper. This trifecta locks the correct shape.

   Three facets:

   1. Goldens — input/expected pairs covering the dominant rewrite
      patterns (rescue / rescue-log).
   2. Properties — defn-wrapper preservation, syntactic validity,
      idempotence.
   3. Mutations — drive the harness with the buggy strategy
      (`:splice-form-at`) and assert at least one property fails. If the
      buggy variant ever silently passes, the property suite is too
      lax.

   Subject: `apply-recipe-to-source` from the apply-harness.

   Strategy parameter: tests pass `:strategy :splice-sexp-at` for the
   correct path; mutation tests pass `:strategy :splice-form-at` to
   prove the property catches the regression."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-carto.cartography.recipes.apply-harness :as h]
            [hive-carto.cartography.recipes.loader :as loader]
            ;; Side-effecting require: registers built-in recipes
            ;; (try-catch-to-hive-dsl, try-finally-to-with-open) at load.
            [hive-carto.cartography.recipes.builtin]))

(use-fixtures :once
  (fn [f] (loader/load-edn-recipes!) (f)))

;; =============================================================================
;; Fixtures — minimal valid Clojure with try/catch patterns
;; =============================================================================

(def ^:private fixture-rescue-nil
  "(ns demo)
(defn get-or-nil [k]
  (when-let [g (some-fn :a :b)]
    (try (g k) (catch Exception _ nil))))")

(def ^:private fixture-rescue-log
  "(ns demo
  (:require [taoensso.timbre :as log]))
(defn risky-query [params]
  (try
    (some-query params)
    (catch Exception e
      (log/debug \"query failed:\" (ex-message e))
      [])))")

(def ^:private fixture-no-match
  "(ns demo)
(defn no-try-here [x] (* 2 x))")

;; =============================================================================
;; Goldens — canonical apply behavior
;; =============================================================================

(deftest golden-rescue-preserves-defn-wrapper
  (testing "Apply rescue rewrite on get-or-nil — defn signature MUST survive"
    (let [out (h/apply-recipe-to-source
               :try-catch-to-hive-dsl
               fixture-rescue-nil
               {:strategy :splice-sexp-at})]
      (is (h/defn-wrapper-preserved? fixture-rescue-nil out)
          (str "defn count regressed; output: " out))
      (is (h/parses? out)
          (str "output does not parse; output: " out))
      (is (re-find #"\(defn get-or-nil " out)
          (str "get-or-nil signature lost; output: " out))
      (is (re-find #"rescue\s+nil" out)
          (str "rescue rewrite not applied; output: " out)))))

(deftest golden-rescue-log-preserves-defn-wrapper
  (testing "Apply rescue-log rewrite on risky-query — full defn survives"
    (let [out (h/apply-recipe-to-source
               :try-catch-to-hive-dsl
               fixture-rescue-log
               {:strategy :splice-sexp-at})]
      (is (h/defn-wrapper-preserved? fixture-rescue-log out))
      (is (h/parses? out))
      (is (re-find #"\(defn risky-query " out)
          "risky-query signature lost"))))

(deftest golden-no-match-source-unchanged
  (testing "Source with no try/catch is byte-identical after apply"
    (let [out (h/apply-recipe-to-source
               :try-catch-to-hive-dsl
               fixture-no-match
               {:strategy :splice-sexp-at})]
      (is (= fixture-no-match out)
          "source without matches must round-trip unchanged"))))

;; =============================================================================
;; Properties — invariants across many inputs
;; =============================================================================

(deftest property-output-parses
  (testing "Every applied output is syntactically valid Clojure"
    (doseq [fixture [fixture-rescue-nil fixture-rescue-log fixture-no-match]]
      (let [out (h/apply-recipe-to-source
                 :try-catch-to-hive-dsl
                 fixture
                 {:strategy :splice-sexp-at})]
        (is (h/parses? out)
            (str "fixture: " (subs fixture 0 (min 40 (count fixture)))
                 " produced unparseable output"))))))

(deftest property-defn-wrapper-preserved
  (testing "defn-count is non-decreasing across the apply step"
    (doseq [fixture [fixture-rescue-nil fixture-rescue-log fixture-no-match]]
      (let [out (h/apply-recipe-to-source
                 :try-catch-to-hive-dsl
                 fixture
                 {:strategy :splice-sexp-at})]
        (is (h/defn-wrapper-preserved? fixture out))))))

(deftest property-idempotence
  (testing "Re-applying the recipe to its own output is a no-op"
    (doseq [fixture [fixture-rescue-nil fixture-rescue-log]]
      (let [opts {:strategy :splice-sexp-at}
            out  (h/apply-recipe-to-source :try-catch-to-hive-dsl fixture opts)]
        (is (h/idempotent? :try-catch-to-hive-dsl out opts))))))

;; =============================================================================
;; Mutation — buggy strategy MUST fail wrapper-preservation
;; =============================================================================

(deftest mutation-splice-form-at-loses-defn
  (testing "BUG sentinel: :splice-form-at strategy MUST drop defn wrappers.
            If this test passes, the wrapper-preservation property is
            too lax — false sense of safety."
    (let [out (h/apply-recipe-to-source
               :try-catch-to-hive-dsl
               fixture-rescue-nil
               {:strategy :splice-form-at})]
      (is (not (h/defn-wrapper-preserved? fixture-rescue-nil out))
          (str "splice-form-at didn't lose the defn wrapper as expected — "
               "the property may be miscounting. Output: " out)))))

(comment
  (clojure.test/run-tests 'hive-carto.cartography.recipes.try-catch-apply-trifecta-test))
