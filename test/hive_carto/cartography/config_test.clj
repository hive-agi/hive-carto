;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.config-test
  "Contract + property tests for CartoConfig.

   Auto-generated property tests via hive-di.testing/defconfig-tests
   (mirrors hive-qdrant.config-test pattern).

   Adapter tests cover the resolution priority asserted by
   `resolve-cartography-config`:
     caller-overrides > hive-mcp config-file > env > :default

   Tests inject (constantly {}) for hive-mcp.config.core to bypass
   the dep — adapter consults overrides via :overrides-fn opt."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-dsl.result :as r]
            [hive-di.testing :as ditest]
            [hive-carto.cartography.config :as cfg]
            [clojure.string :as str]))

;; ---- Auto-generated property tests (round-trip + env) ---------------------
;;
;; Generates:
;;   CartoConfig-totality        — resolver never throws
;;   CartoConfig-defaults-only   — defaults alone resolve
;;   CartoConfig-roundtrip       — resolved config survives EDN round-trip
;;   CartoConfig-field-mutations — removing each default is graceful

(ditest/defconfig-tests CartoConfig cfg/CartoConfig-fields
  :num-tests 100)

;; ---- Adapter priority tests -----------------------------------------------

(deftest file-overrides-win-over-env
  (testing "hive-mcp config-file (overrides-fn) beats env per priority"
    (let [env    {"CARTO_BACKEND" "qdrant"}
          result (cfg/resolve-cartography-config
                   {:overrides-fn (constantly {:preferred-backend :chroma})
                    :env-fn       #(get env %)})]
      (is (r/ok? result))
      (is (= :chroma (-> result :ok :preferred-backend))
          "config-file override must win over env"))))

(deftest caller-overrides-win-over-file
  (testing "explicit :caller-overrides beats overrides-fn (file)"
    (let [result (cfg/resolve-cartography-config
                   {:caller-overrides {:preferred-backend :foo}
                    :overrides-fn     (constantly {:preferred-backend :chroma})
                    :env-fn           (constantly nil)})]
      (is (r/ok? result))
      (is (= :foo (-> result :ok :preferred-backend))
          "caller-overrides must win over file"))))

(deftest type-mismatch-yields-resolution-failed
  (testing "CARTO_STRICT='not-a-bool' → :err :config/resolution-failed (no nil-mask)"
    (let [env    {"CARTO_STRICT" "not-a-bool"}
          result (cfg/resolve-cartography-config
                   {:overrides-fn (constantly {})
                    :env-fn       #(get env %)})]
      (is (r/err? result))
      (is (= :config/resolution-failed (:error result))
          (str "Expected :config/resolution-failed, got: " (pr-str result))))))

(defn- temp-dir ^java.io.File []
  (doto (.toFile (java.nio.file.Files/createTempDirectory
                  "carto-config-" (make-array java.nio.file.attribute.FileAttribute 0)))
    (.deleteOnExit)))

(deftest scope->project-dir-retries-after-a-project-tree-refresh
  (testing "a project-id the tree has not indexed YET resolves through the
            refresh-and-retry step instead of falling through to the
            <hive-root>/<project-id> guess"
    (let [root      (temp-dir)
          indexed?  (atom false)
          refreshes (atom 0)
          keys-seen (atom [])
          dir       (doto (java.io.File. root "late-project") (.mkdirs))
          ;; Mirrors the real `ensure-project-tree-fresh!`: 3-arity, and a
          ;; RESULT, not a bare boolean. The repair key is what the circuit
          ;; breaker in handlers.scope-expand counts attempts against, so it
          ;; must reach the refresh; and only the ok rail licenses the retry.
          ports     {:project-by-id (fn [pid] (when @indexed?
                                                {:project/path (str root "/" pid)}))
                     :ensure-tree!  (fn [_start-dir pred repair-key]
                                      (swap! refreshes inc)
                                      (swap! keys-seen conj repair-key)
                                      (reset! indexed? true)
                                      (if (pred)
                                        (r/ok {:repair-key repair-key})
                                        (r/err :project-tree/still-missing
                                               {:repair-key repair-key})))}]
      (is (= (.getPath dir) (cfg/scope->project-dir "late-project" ports)))
      (is (= 1 @refreshes) "the refresh runs exactly once, not per lookup")
      (is (= ["late-project"] @keys-seen)
          "the project-id is forwarded as the breaker's repair key")))

  (testing "the refresh is NOT attempted when the id already resolves"
    (let [root      (temp-dir)
          refreshes (atom 0)
          dir       (doto (java.io.File. root "known") (.mkdirs))]
      (is (= (.getPath dir)
             (cfg/scope->project-dir
              "known"
              {:project-by-id (fn [pid] {:project/path (str root "/" pid)})
               :ensure-tree!  (fn [_ _ _] (swap! refreshes inc) (r/ok :fresh))})))
      (is (zero? @refreshes))))

  (testing "with no refresh path available the <hive-root>/<id> fallback stands"
    (is (str/ends-with? (cfg/scope->project-dir "nowhere" {}) "/nowhere"))))
