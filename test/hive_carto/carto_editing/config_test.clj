;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.config-test
  "Contract + property tests for CartoEditingConfig.

   Auto-generated property tests via hive-di.testing/defconfig-tests
   (mirrors hive-carto.cartography.config-test pattern).

   Adapter tests cover the resolution priority asserted by
   `resolve-carto-editing-config`:
     caller-overrides > hive-mcp config-file > env > :default

   Tests inject (constantly {}) for hive-mcp.config.core to bypass
   the dep — adapter consults overrides via :overrides-fn opt."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-dsl.result :as r]
            [hive-di.testing :as ditest]
            [hive-carto.carto-editing.config :as cfg]))

;; ---- Auto-generated property tests (round-trip + env) ---------------------
;;
;; Generates:
;;   CartoEditingConfig-totality        — resolver never throws
;;   CartoEditingConfig-defaults-only   — defaults alone resolve
;;   CartoEditingConfig-roundtrip       — resolved config survives EDN round-trip
;;   CartoEditingConfig-field-mutations — removing each default is graceful

(ditest/defconfig-tests CartoEditingConfig cfg/CartoEditingConfig-fields
  :num-tests 50)

;; ---- Adapter priority tests -----------------------------------------------

(deftest defaults-only-resolves
  (testing "no env, no overrides → defconfig defaults populate every field"
    (let [result (cfg/resolve-carto-editing-config
                   {:overrides-fn (constantly {})
                    :env-fn       (constantly nil)})]
      (is (r/ok? result))
      (is (= 60000 (-> result :ok :tool-budget-ms))
          "tool-budget-ms default = 60000")
      (is (string? (-> result :ok :hive-root))
          "hive-root default is a string (user.home/PP/hive)"))))

(deftest env-beats-default
  (testing "HIVE_CARTO_TOOL_BUDGET_MS coerces from string to int"
    (let [env    {"HIVE_CARTO_TOOL_BUDGET_MS" "12345"}
          result (cfg/resolve-carto-editing-config
                   {:overrides-fn (constantly {})
                    :env-fn       #(get env %)})]
      (is (r/ok? result))
      (is (= 12345 (-> result :ok :tool-budget-ms))
          "env value coerced via :int type")))
  (testing "HIVE_ROOT env populates hive-root field"
    (let [env    {"HIVE_ROOT" "/tmp/fake-hive"}
          result (cfg/resolve-carto-editing-config
                   {:overrides-fn (constantly {})
                    :env-fn       #(get env %)})]
      (is (r/ok? result))
      (is (= "/tmp/fake-hive" (-> result :ok :hive-root))))))

(deftest file-overrides-win-over-env
  (testing "hive-mcp config-file (overrides-fn) beats env per priority"
    (let [env    {"HIVE_CARTO_TOOL_BUDGET_MS" "1000"
                  "HIVE_ROOT"                 "/tmp/env-root"}
          result (cfg/resolve-carto-editing-config
                   {:overrides-fn (constantly {:tool-budget-ms 9999
                                               :hive-root      "/tmp/file-root"})
                    :env-fn       #(get env %)})]
      (is (r/ok? result))
      (is (= 9999 (-> result :ok :tool-budget-ms))
          "config-file override must win over env")
      (is (= "/tmp/file-root" (-> result :ok :hive-root))
          "config-file hive-root must win over env"))))

(deftest caller-overrides-win-over-file
  (testing "explicit :caller-overrides beats overrides-fn (file)"
    (let [result (cfg/resolve-carto-editing-config
                   {:caller-overrides {:tool-budget-ms 42}
                    :overrides-fn     (constantly {:tool-budget-ms 9999})
                    :env-fn           (constantly nil)})]
      (is (r/ok? result))
      (is (= 42 (-> result :ok :tool-budget-ms))
          "caller-overrides must win over file"))))

(deftest type-mismatch-yields-resolution-failed
  (testing "HIVE_CARTO_TOOL_BUDGET_MS='not-a-number' → :err :config/resolution-failed"
    (let [env    {"HIVE_CARTO_TOOL_BUDGET_MS" "not-a-number"}
          result (cfg/resolve-carto-editing-config
                   {:overrides-fn (constantly {})
                    :env-fn       #(get env %)})]
      (is (r/err? result))
      (is (= :config/resolution-failed (:error result))
          (str "Expected :config/resolution-failed, got: " (pr-str result))))))

(deftest helpers-fall-back-on-failure
  (testing "tool-budget-ms / hive-root convenience helpers resolve under defaults"
    ;; These helpers use the default resolver, which on this dev box has
    ;; hive-mcp on the classpath but no env vars set; they should still
    ;; produce sane fallbacks.
    (is (integer? (cfg/tool-budget-ms)))
    (is (string? (cfg/hive-root)))))
