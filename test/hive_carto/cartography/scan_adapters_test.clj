;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan-adapters-test
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.scan.adapters :as adapters]
            [hive-carto.cartography.scan.ports :as ports]
            [hive-carto.cartography.scan.progress :as progress]))

(deftest hcr-scope-resolver-expands-visible-tags
  (testing "IScopeResolver delegates to visible-scope-tags after canonicalizing"
    (let [seen     (atom nil)
          resolver (adapters/->HcrScopeResolver
                    (fn [project-id]
                      (reset! seen project-id)
                      #{"scope:project:hive" "scope:project:hive-knowledge"})
                    (fn [project-id] (str project-id "-canon")))]
      (is (= #{"scope:project:hive" "scope:project:hive-knowledge"}
             (ports/-scope-tags resolver "hive-knowledge")))
      (is (= "hive-knowledge-canon" @seen)))))

(deftest hcr-scope-resolver-falls-back-to-self-scope
  (testing "missing HCR keeps degraded scans queryable by self scope"
    (let [resolver (adapters/->HcrScopeResolver nil identity)]
      (is (= #{"scope:project:hive-knowledge"}
             (ports/-scope-tags resolver "hive-knowledge")))))
  (testing "global keeps historical scope tag"
    (let [resolver (adapters/->HcrScopeResolver (constantly #{}) identity)]
      (is (= #{"scope:global"}
             (ports/-scope-tags resolver "global"))))))

(deftest inject-scope-tags-uses-scope-resolver
  (testing "explicit scope tags are caller-owned and preserved"
    (let [resolver (adapters/->HcrScopeResolver
                    (constantly #{"scope:project:ignored"})
                    identity)]
      (is (= ["carto" "scope:project:explicit"]
             (adapters/inject-scope-tags resolver
                                         ["carto" "scope:project:explicit"]
                                         "hive-knowledge")))))
  (testing "unscoped tags receive resolver tags without duplicating existing tags"
    (let [resolver (adapters/->HcrScopeResolver
                    (constantly #{"carto" "scope:project:hive"})
                    identity)]
      (is (= ["carto" "qn:x/y" "scope:project:hive"]
             (adapters/inject-scope-tags resolver
                                         ["carto" "qn:x/y"]
                                         "hive-knowledge"))))))

(deftest atom-progress-sink-delegates-to-progress-ns
  (let [calls (atom [])
        sink  (adapters/->AtomProgressSink)]
    (with-redefs [progress/reset-progress!    (fn [& args] (swap! calls conj [:reset args]) :reset)
                  progress/mark-queued!       (fn [& args] (swap! calls conj [:queued args]) :queued)
                  progress/set-phase!         (fn [& args] (swap! calls conj [:phase args]) :phase)
                  progress/mark-throttled!    (fn [& args] (swap! calls conj [:throttled args]) :throttled)
                  progress/tick-files-seen!   (fn [& args] (swap! calls conj [:tick args]) :tick)
                  progress/progress           (fn [& args] (swap! calls conj [:progress args]) {:phase :kg})]
      (is (= :reset (ports/-reset-progress! sink "hive-knowledge" 10)))
      (is (= :queued (ports/-mark-queued! sink "hive-knowledge" 1 3)))
      (is (= :phase (ports/-set-phase! sink "hive-knowledge" :kg)))
      (is (= :throttled (ports/-mark-throttled! sink "hive-knowledge" 82 nil)))
      (is (= :tick (ports/-tick-files-seen! sink "hive-knowledge")))
      (is (= {:phase :kg} (ports/-progress sink "hive-knowledge")))
      (is (= [[:reset ["hive-knowledge" 10]]
              [:queued ["hive-knowledge" 1 3]]
              [:phase ["hive-knowledge" :kg]]
              [:throttled ["hive-knowledge" 82 nil]]
              [:tick ["hive-knowledge"]]
              [:progress ["hive-knowledge"]]]
             @calls)))))

(deftest source-path-sync-delegates-to-bridges
  (testing "unchanged config with a fresh dump skips side effects"
    (let [calls (atom [])
          fresh-ts (+ 100000 (quot (System/currentTimeMillis) 1000))
          syncer (adapters/->SourcePathSync
                  (fn [project-dir]
                    (swap! calls conj [:ensure project-dir])
                    {:changed? false})
                  (fn [project-dir]
                    (swap! calls conj [:pid project-dir])
                    "sidecar-id")
                  (fn [sidecar-id]
                    (swap! calls conj [:refresh sidecar-id]))
                  (fn [sidecar-id]
                    (swap! calls conj [:dump-ts sidecar-id])
                    fresh-ts))]
      (is (= {:changed? false}
             (ports/-sync-source-paths! syncer "hive-knowledge" "/workspace/hive-knowledge")))
      (is (= [[:ensure "/workspace/hive-knowledge"]
              [:pid "/workspace/hive-knowledge"]
              [:dump-ts "sidecar-id"]]
             @calls))))
  (testing "changed config refreshes sidecar analysis but never clears scan state"
    (let [calls (atom [])
          syncer (adapters/->SourcePathSync
                  (fn [project-dir]
                    (swap! calls conj [:ensure project-dir])
                    {:changed? true :paths ["src" "test"]})
                  (fn [project-dir]
                    (swap! calls conj [:pid project-dir])
                    "sidecar-id")
                  (fn [sidecar-id]
                    (swap! calls conj [:refresh sidecar-id]))
                  (fn [sidecar-id]
                    (swap! calls conj [:dump-ts sidecar-id])
                    nil))]
      (is (= {:changed? true :paths ["src" "test"] :refreshed :config-widened}
             (ports/-sync-source-paths! syncer "hive-knowledge" "/workspace/hive-knowledge")))
      ;; d9b7c3f: the call log is the guard — a reintroduced mid-scan
      ;; clear-scan-state! would appear here and re-redden this assertion.
      (is (= [[:ensure "/workspace/hive-knowledge"]
              [:pid "/workspace/hive-knowledge"]
              [:refresh "sidecar-id"]]
             @calls)))))
