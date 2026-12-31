;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan-source-paths-sync-test
  "Wiring lock: both scan entrypoints sync .lsp/config.edn :source-paths before
   LSP resolution. On a real config change the sync refreshes the sidecar
   analysis but MUST NOT reset scan-state — the sync runs inside a scan that has
   already seeded :running and will finalize; clearing mid-scan blanked `status`
   for the whole scan.

   sync-source-paths! resolves its lsp-mcp bridges lazily and the LSP analyzer
   through a guarded resolve, so on the committed test classpath neither is
   present and the real sidecar refresh never fires here. We spy the in-module
   ensure-source-paths! to prove the sync ran on each entrypoint, and drive the
   sync adapter directly to prove scan-state survives the :changed? branch."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.scan :as scan]
            [hive-carto.cartography.scan.adapters :as adapters]
            [hive-carto.cartography.scan.ports :as ports]
            [hive-carto.cartography.source-paths :as sp]
            [hive-carto.cartography.config :as ccfg]
            [hive-carto.cartography.scope :as scope]))

(defn- run-scan-with-spies
  "Drive `scan-thunk` with ensure-source-paths! spied. `ensure-result` controls
   the :changed? branch. Returns {:ensure N}."
  [ensure-result scan-thunk]
  (let [ensure-calls (atom 0)]
    (with-redefs [scope/invalidate-on-scan! (fn [& _] 0)
                  ccfg/resolve-scope-or-pwd (fn [_] "sp-sync-test-scope")
                  ccfg/scope->project-dir   (fn [_] "/tmp/sp-sync-test-proj")
                  sp/ensure-source-paths!   (fn [_] (swap! ensure-calls inc) ensure-result)]
      (scan-thunk))
    {:ensure @ensure-calls}))

(deftest scan-project!-syncs-source-paths
  (testing "scan-project! calls ensure-source-paths! before LSP resolution"
    (let [c (run-scan-with-spies {:changed? false}
                                 #(scan/scan-project! {:scope "sp-sync-test-scope"}))]
      (is (= 1 (:ensure c)) "ensure-source-paths! ran exactly once"))))

(deftest scan-files!-also-syncs-source-paths
  (testing "scan-files! (incremental) runs the same pre-scan sync"
    (let [c (run-scan-with-spies {:changed? false}
                                 #(scan/scan-files! {:scope "sp-sync-test-scope" :files []}))]
      (is (= 1 (:ensure c))))))

(deftest source-path-sync-preserves-running-scan-state-on-change
  (testing "on a :changed? config-widen the sync refreshes analysis but does NOT wipe an active :running scan-state"
    (let [refreshed (atom 0)
          rec (adapters/->SourcePathSync
                (fn [_] {:changed? true :source-paths #{"src" "test"}}) ; ensure -> changed
                (fn [_] "sidecar-pid")                                  ; project-id-for
                (fn [_] (swap! refreshed inc))                          ; refresh-analysis
                (fn [_] nil))                                           ; dump-ts
          ss  @(requiring-resolve 'hive-carto.cartography.handlers.core/scan-state)
          pid "sp-preserve-test"]
      (try
        (swap! ss assoc pid {:status :running :started-at 123})
        (let [res (ports/-sync-source-paths! rec pid "/tmp/proj")]
          (is (true? (:changed? res)) "the :changed? branch ran")
          (is (= :config-widened (:refreshed res)) "sidecar refresh tag surfaced")
          (is (= 1 @refreshed) "refresh-analysis fired")
          (is (= {:status :running :started-at 123} (get @ss pid))
              "the seeded :running scan-state survived the sync (not wiped)"))
        (finally (swap! ss dissoc pid))))))
