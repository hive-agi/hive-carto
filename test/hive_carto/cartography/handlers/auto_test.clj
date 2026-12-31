;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.handlers.auto-test
  "Boundary-layer tests for handle-auto.

   Verifies dispatch correctness — :cold delegates to handle-scan,
   :warm-stale to handle-sync, :warm-fresh returns a no-op response —
   plus the :paths force-rescan escape hatch."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-carto.cartography.handlers.auto :as auto]
            [hive-carto.cartography.handlers.core :as core]
            [hive-carto.cartography.baseline :as baseline]))

;; =============================================================================
;; Dispatch — strategy → handler delegation
;; =============================================================================

(deftest handle-auto-cold-invokes-scan
  (testing ":cold descriptor delegates to core/handle-scan"
    (let [scan-calls (atom [])
          sync-calls (atom [])]
      (with-redefs [baseline/classify-scope (fn [_] {:strategy :cold
                                                     :baseline 0
                                                     :stale    0
                                                     :scope    "new"})
                    core/handle-scan        (fn [params]
                                              (swap! scan-calls conj params)
                                              {:type "text" :text "scan-started"})
                    core/handle-sync        (fn [params]
                                              (swap! sync-calls conj params)
                                              {:type "text" :text "sync-ran"})]
        (let [resp (auto/handle-auto {:scope "new"})]
          (is (= 1 (count @scan-calls)))
          (is (zero? (count @sync-calls)))
          (is (= :cold (:strategy resp)))
          (is (= "scan-started" (:text resp))))))))

(deftest handle-auto-warm-stale-invokes-sync
  (testing ":warm-stale descriptor delegates to core/handle-sync"
    (let [scan-calls (atom [])
          sync-calls (atom [])]
      (with-redefs [baseline/classify-scope (fn [_] {:strategy :warm-stale
                                                     :baseline 40
                                                     :stale    3
                                                     :scope    "warm"})
                    core/handle-scan        (fn [p]
                                              (swap! scan-calls conj p)
                                              {:type "text" :text "scan-ran"})
                    core/handle-sync        (fn [p]
                                              (swap! sync-calls conj p)
                                              {:type "text" :text "sync-ran"})]
        (let [resp (auto/handle-auto {:scope "warm"})]
          (is (zero? (count @scan-calls)))
          (is (= 1 (count @sync-calls)))
          (is (= :warm-stale (:strategy resp)))
          (is (= "sync-ran" (:text resp))))))))

(deftest handle-auto-warm-fresh-is-noop
  (testing ":warm-fresh returns no-op envelope without invoking scan or sync"
    (let [scan-calls (atom [])
          sync-calls (atom [])]
      (with-redefs [baseline/classify-scope (fn [_] {:strategy :warm-fresh
                                                     :baseline 40
                                                     :stale    0
                                                     :scope    "fresh"})
                    core/handle-scan        (fn [p] (swap! scan-calls conj p))
                    core/handle-sync        (fn [p] (swap! sync-calls conj p))]
        (let [resp (auto/handle-auto {:scope "fresh"})]
          (is (zero? (count @scan-calls)))
          (is (zero? (count @sync-calls)))
          (is (= :warm-fresh (:strategy resp)))
          ;; no-op response carries the baseline + scope for caller telemetry
          (is (re-find #"up to date" (:text resp))))))))

;; =============================================================================
;; :paths — force-rescan escape hatch
;; =============================================================================

(deftest handle-auto-paths-forces-warm-stale-when-baseline-exists
  (testing ":paths upgrades :warm-fresh to :warm-stale (forces sync)"
    (let [sync-calls (atom [])]
      (with-redefs [baseline/classify-scope (fn [_] {:strategy :warm-fresh
                                                     :baseline 10
                                                     :stale    0
                                                     :scope    "x"})
                    core/handle-sync        (fn [p]
                                              (swap! sync-calls conj p)
                                              {:type "text" :text "synced"})]
        (let [resp (auto/handle-auto {:scope "x" :paths ["/abs/file.clj"]})]
          (is (= 1 (count @sync-calls)))
          (is (= :warm-stale (:strategy resp)))
          (is (= ["/abs/file.clj"] (:paths (first @sync-calls)))))))))

(deftest handle-auto-paths-does-not-override-cold
  (testing ":paths on a cold scope still routes to :cold (scan must build baseline first)"
    (let [scan-calls (atom [])
          sync-calls (atom [])]
      (with-redefs [baseline/classify-scope (fn [_] {:strategy :cold
                                                     :baseline 0
                                                     :stale    0
                                                     :scope    "fresh"})
                    core/handle-scan        (fn [p]
                                              (swap! scan-calls conj p)
                                              {:type "text" :text "scan-started"})
                    core/handle-sync        (fn [p]
                                              (swap! sync-calls conj p)
                                              {:type "text" :text "sync-ran"})]
        (let [resp (auto/handle-auto {:scope "fresh" :paths ["/abs/x.clj"]})]
          (is (= 1 (count @scan-calls)))
          (is (zero? (count @sync-calls)))
          (is (= :cold (:strategy resp))))))))

;; =============================================================================
;; Default-arm — defensive fallback
;; =============================================================================

(deftest handle-auto-unknown-strategy-returns-error-text
  (testing "unexpected strategy returns text-result with :error field"
    (with-redefs [baseline/classify-scope (fn [_] {:strategy :bogus :scope "x"})]
      (let [resp (auto/handle-auto {:scope "x"})]
        (is (= "text" (:type resp)))
        (is (re-find #"Unknown strategy" (:text resp)))))))
