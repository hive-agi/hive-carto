;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.read.resolve-budget-trifecta-test
  "Trifecta tests (unit + property + golden) pinning the gate + budget
   surface of `hive-carto.artisan.carto.read.resolve`:

     - `mcp-tool-budget-ms` resolves to a positive Long at namespace-load
     - `qn-query-gate` is a bound gate value (not Var$Unbound)
     - `bg-pool` defonce returns a delay (not Var$Unbound)
     - `try-resolve` is a 1-arg fn — calling it does NOT mutate the
       module-level vars (the regression that caused this bug)
     - `run-budgeted` honors the budget contract: fast thunks return
       their value, slow thunks return the timeout value
     - The three top-level vars survive a fresh ns load.

   Regression: 20260528150141-6fa714cb — pre-fix the file had `defn
   try-resolve [sym]` opened at line 29 and only closed at line 63,
   so `bg-pool`, `qn-query-gate`, `mcp-tool-budget-ms` were nested
   defs inside try-resolve's body. The vars interned at compile time
   stayed Var$Unbound until try-resolve was first called, and any
   numeric use of `mcp-tool-budget-ms` (deref-safe timeout, ScheduledFuture
   timeout) threw `ClassCastException: Var$Unbound cannot be cast to Number`.

   These tests would have caught the regression at the first run."
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.test.check.clojure-test :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-test.golden :refer [deftest-golden]]
            [hive-carto.artisan.carto.read.resolve :as resolve]
            [hive-carto.runtime.ports :as ports]))

;; =============================================================================
;; Unit — module-load invariants
;; =============================================================================

(deftest mcp-tool-budget-ms-bound-at-load
  (testing "mcp-tool-budget-ms is a positive Long, not Var$Unbound"
    (is (not= clojure.lang.Var$Unbound (class resolve/mcp-tool-budget-ms))
        "the var must be BOUND at ns load — regression 20260528150141-6fa714cb")
    (is (number? resolve/mcp-tool-budget-ms)
        "must coerce to a numeric for deref-safe budget arg")
    (is (pos? resolve/mcp-tool-budget-ms)
        "must be > 0 — zero or negative would short-circuit every cold query")))

(deftest qn-query-gate-bound-at-load
  (testing "qn-query-gate is a gate value, not Var$Unbound"
    (is (not= clojure.lang.Var$Unbound (class resolve/qn-query-gate))
        "the gate var must be BOUND at ns load")
    (is (some? resolve/qn-query-gate)
        "qn-query-gate must hold a gate object")))

(deftest bg-pool-bound-at-load
  (testing "bg-pool defonce holds a delay value, not Var$Unbound"
    (is (not= clojure.lang.Var$Unbound (class resolve/bg-pool))
        "the bg-pool var must be BOUND at ns load (defonce semantics)")
    (is (delay? resolve/bg-pool)
        "bg-pool wraps the pool construction in a delay")))

(deftest try-resolve-is-side-effect-free
  (testing "calling try-resolve does not re-define module vars"
    (let [budget-before resolve/mcp-tool-budget-ms
          gate-before   resolve/qn-query-gate
          _             (resolve/try-resolve 'clojure.core/inc)
          budget-after  resolve/mcp-tool-budget-ms
          gate-after    resolve/qn-query-gate]
      (is (= budget-before budget-after)
          "mcp-tool-budget-ms must not change as a side effect of try-resolve")
      (is (= gate-before gate-after)
          "qn-query-gate must not change as a side effect of try-resolve"))))

(deftest try-resolve-resolves-real-vars
  (testing "try-resolve returns Var for resolvable syms, nil otherwise"
    (is (var? (resolve/try-resolve 'clojure.core/inc))
        "well-known sym should resolve to its var")
    (is (nil? (resolve/try-resolve 'this.ns/does-not-exist))
        "unresolvable sym should return nil (via rescue), not throw")))

;; =============================================================================
;; Unit — run-budgeted contract
;; =============================================================================

(deftest run-budgeted-returns-thunk-value-on-fast-thunk
  (testing "fast thunk completes inside the budget — returns its value"
    (is (= ::ok
           (resolve/run-budgeted :test/fast (constantly ::ok) ::timeout)))))

(deftest run-budgeted-returns-timeout-on-slow-thunk
  (testing "thunk that exceeds budget returns timeout-val with attached err"
    ;; The thunk sleeps longer than the budget. We expect timeout-val
    ;; (here a tagged map) carrying the budget-exhausted Result attached
    ;; via cerr/attach-result. The wall-clock is 65s default budget, so
    ;; we shrink it via with-redefs for a fast test.
    (with-redefs [resolve/mcp-tool-budget-ms 50]
      (let [out (resolve/run-budgeted
                  :test/slow
                  (fn [] (Thread/sleep 500) ::completed)
                  {:status :timeout})]
        (is (= :timeout (:status out))
            "slow thunk must surface the caller-supplied timeout value")))))

(deftest run-budgeted-does-not-throw-on-default-budget
  (testing "with module-level budget (regression coverage): no NPE / cast"
    (is (= ::ok
           (resolve/run-budgeted :test/baseline (constantly ::ok) ::timeout))
        "before the fix this threw ClassCastException Var$Unbound -> Number")))

;; =============================================================================
;; Property — run-budgeted preserves identity for any fast thunk value
;; =============================================================================

(tc/defspec run-budgeted-identity-fast-thunks 30
  (prop/for-all
    [v (gen/one-of [gen/small-integer gen/string-alphanumeric
                    (gen/return nil) (gen/return :kw)
                    (gen/vector gen/small-integer 0 5)])]
    (= v (resolve/run-budgeted :test/prop (constantly v) ::sentinel))))

;; =============================================================================
;; Golden — pin the module-level surface shape
;; =============================================================================

(deftest-golden module-load-surface
  "test/golden/artisan/carto/read/resolve-module-surface.edn"
  {:mcp-tool-budget-ms-class (.getName (class resolve/mcp-tool-budget-ms))
   :qn-query-gate-class      (.getName (class resolve/qn-query-gate))
   :bg-pool-class            (.getName (class resolve/bg-pool))
   ;; `invokable?`, not `fn?`: try-resolve is a var re-export of the single
   ;; definition in hive-carto.resolve, and a Var is callable but not fn?.
   ;; The surface being pinned is "present and callable", which is what this
   ;; predicate states and what fn? only approximated.
   :try-resolve-fn?          (ports/invokable? resolve/try-resolve)
   :run-budgeted-fn?         (fn? resolve/run-budgeted)
   :budget-positive?         (pos? resolve/mcp-tool-budget-ms)})
