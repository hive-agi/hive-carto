;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.detector-cache-invalidation-test
  "Contract for scope-aware detector cache invalidation (G3): a scan/sync
   completion for scope X must force the next detector run for X to recompute
   synchronously, while leaving other scopes' cached entries intact.

   Guards the 2026-06-03 fix: detector invalidation runs through a direct,
   bus-independent `invalidate-detector-scope!` rather than an event dispatched
   on a bus the per-scope handler does not listen on.

   Both invalidation tests need the detector cache ENABLED. With it off they
   SKIP by name rather than degrading to a tautology or an empty body — the
   printed line is what CI counts."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-cache.config :as cfg]
            [hive-cache.events :as cev]
            [hive-carto.cartography.test-support.carto-isolation :as iso]
            [hive-carto.cartography.detectors.core :as detectors]
            [hive-carto.cartography.detectors.cache :as dcache]))

(def ^:private det-key :test-g3-invalidation)

(use-fixtures :once
  (fn [run]
    (detectors/register! det-key
      {:name "test-g3-invalidation" :description "G3 regression detector"
       :run-fn (fn [_] [{:qn "t/x" :file "/t.clj" :line 1 :reason "r" :confidence 1.0}])})
    (run)))

(defn- src [scope]
  (:source (dcache/run-detector-cached det-key {:scope scope :limit 50})))

(defn- fresh-scope
  "Run-unique scope name: `label` suffixed with a nanotime discriminator."
  [label]
  (str label "-" (System/nanoTime)))

(deftest invalidate-detector-scope-forces-recompute
  (if-not (cfg/cache-enabled? :detector)
    (iso/skip-note! "invalidate-detector-scope-forces-recompute"
                    "detector cache disabled in this config — invalidation is a no-op by construction")
    (testing "miss -> hit -> (invalidate) -> miss, synchronously"
      (let [scope (fresh-scope "g3-test-scope-1")]
        (is (= :miss (src scope)) "first run computes")
        (is (= :hit  (src scope)) "second run is cached")
        (cev/invalidate-detector-scope! scope)
        (is (= :miss (src scope)) "post-invalidation run recomputes without a settle delay")))))

(deftest invalidation-is-scope-local
  (if-not (cfg/cache-enabled? :detector)
    (iso/skip-note! "invalidation-is-scope-local"
                    "detector cache disabled in this config — scope-locality cannot be observed")
    (testing "invalidating scope A does not evict scope B"
      (let [a (fresh-scope "g3-scope-A2")
            b (fresh-scope "g3-scope-B2")]
        (src a) (src b)
        (is (= :hit (src a)))
        (is (= :hit (src b)))
        (cev/invalidate-detector-scope! a)
        (is (= :miss (src a)) "A recomputes")
        (is (= :hit  (src b)) "B survives A's invalidation")))))

;; =============================================================================
;; Cache-key encoding — global / scope composite (rehomed from hive-cache)
;; =============================================================================

(deftest cache-key-corpus-version-is-global-scope-pair
  ;; Contract change (tw8/detect-cache-key): the key now carries a third
  ;; segment, the detector's code version (its re-registration stamp), so a
  ;; reloaded detector never serves the old code's rows. The global and scope
  ;; halves keep their meaning and position. The test registers its own probe
  ;; so the code segment exists regardless of which detector namespaces the
  ;; run happened to load (an unregistered detector has no code version).
  (let [probe ::cache-key-shape-probe]
    (try
      (detectors/register! probe {:run-fn (fn [_] [])})
      (testing "build-cache-key encodes global/scope/code"
        (let [scope (fresh-scope "cache-key-shape")
              k     (dcache/build-cache-key probe scope {})
              cv    (:corpus-version k)]
          (is (string? cv))
          (is (re-matches #"\d+/\d+/\d+" cv)
              (str "expected \"global/scope/code\" shape; got: " cv))))
      (finally
        (detectors/unregister! probe)))))

(deftest scope-bump-changes-only-target-scope-keys
  (testing "invalidating scope A changes A's cache-key but not B's"
    (let [a    (fresh-scope "cache-key-A")
          b    (fresh-scope "cache-key-B")
          k-a1 (dcache/build-cache-key :inline-cand a {})
          k-b1 (dcache/build-cache-key :inline-cand b {})]
      (cev/invalidate-detector-scope! a)
      (let [k-a2 (dcache/build-cache-key :inline-cand a {})
            k-b2 (dcache/build-cache-key :inline-cand b {})]
        (is (not= (:corpus-version k-a1) (:corpus-version k-a2))
            "scope A's keys MUST get a new corpus-version")
        (is (= (:corpus-version k-b1) (:corpus-version k-b2))
            "scope B's keys MUST be byte-identical after A's invalidation")))))
