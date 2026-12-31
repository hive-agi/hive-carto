;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.backend-verify-test
  "Integration tests for verify-carto-backend! / sentinel pin (carto-
   persistence-fix plan, step-9). 2-session backend-mismatch scenarios
   with in-mem stub IMemoryStore impls — no real qdrant/chroma classpath.

   Test seam: handlers.core/resolve-fn is `with-redefs`'d to spy event
   dispatch without loading the event system (avoids prom/malli
   side-effects in unit tests). Protocol registry, sentinel module, and
   scan/pin-sentinel-if-needed! exercised against a defrecord StubStore
   that surfaces :backend-key for the pin-sentinel-if-needed! lookup."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-carto.cartography.config :as carto-config]
            [hive-carto.cartography.handlers.core :as hcore]
            [hive-carto.cartography.scan :as scan]
            [hive-carto.cartography.sentinel :as sentinel]
            [hive-spi.memory.ports :as proto]
            [hive-spi.memory.registry :as reg]
            [hive-carto.cartography.scan.adapters :as adapters]))

;; -----------------------------------------------------------------------------
;; Stub IMemoryStore. defrecord so (:backend-key store) ILookup works in
;; pin-sentinel-if-needed!. Method bodies return inert values — none is
;; exercised; only :backend-key + store-status drive the SUT.
;; -----------------------------------------------------------------------------

(defrecord StubStore [backend-key]
  proto/IMemoryStore
  (connect! [_ _] :ok)              (disconnect! [_] :ok)
  (connected? [_] true)             (health-check [_] {:healthy? true})
  (add-entry! [_ _] nil)            (get-entry [_ _] nil)
  (update-entry! [_ _ _] nil)       (delete-entry! [_ _] nil)
  (query-entries [_ _] [])
  (search-similar [_ _ _] [])       (supports-semantic-search? [_] false)
  (cleanup-expired! [_] 0)          (entries-expiring-soon [_ _ _] [])
  (find-duplicate [_ _ _ _] nil)
  (store-status [this] {:backend (:backend-key this)})
  (reset-store! [_] :ok))

;; -----------------------------------------------------------------------------
;; Per-test fixtures: temp sentinel path, clean registry, stubbed config.
;; -----------------------------------------------------------------------------

(def ^:dynamic *sentinel-path* nil)

(defn- temp-sentinel-path []
  (str (System/getProperty "java.io.tmpdir")
       "/carto-test-sentinel-" (System/nanoTime) ".edn"))

(defn- stub-config []
  {:ok {:sentinel-path     *sentinel-path*
        :collection-name   "carto_test"
        :preferred-backend :qdrant
        :strict-mode?      true}})

(use-fixtures :each
  (fn [t]
    (binding [*sentinel-path* (temp-sentinel-path)]
      (reg/reset-registry!)
      (reset! hcore/scan-state {})
      (hcore/clear-degraded-state!)
      (try
        (with-redefs [carto-config/resolve-cartography-config
                      (fn [& _] (stub-config))]
          (t))
        (finally
          (reg/reset-registry!)
          (hcore/clear-degraded-state!)
          (sentinel/clear! *sentinel-path*))))))

;; -----------------------------------------------------------------------------
;; Spy on hive.events/dispatch-sync via handlers.core/resolve-fn redef.
;; Delegates non-event symbols to the original requiring-resolve pathway so
;; protocol lookups (registered-stores, store-status) still work.
;; -----------------------------------------------------------------------------

(defn- spy-resolve [events-atom]
  (let [orig (var-get #'hcore/resolve-fn)]
    (fn [sym]
      (if (= sym 'hive.events/dispatch-sync)
        (fn [ev] (swap! events-atom conj ev))
        (orig sym)))))

(defn- mismatch-event? [events]
  (some #(= :carto/backend-mismatch (first %)) events))

(defn- store-unavailable-event? [events]
  (some #(= :carto/store-unavailable (first %)) events))

(defn- spi-only-resolve
  "resolve-fn that hides every hive-mcp.protocols.memory alias — the resolution
   surface carto has when the hive-mcp host is off the classpath. Event
   dispatch still reaches the spy, so mismatch events stay observable."
  [events-atom]
  (let [spy (spy-resolve events-atom)]
    (fn [sym]
      (when-not (= "hive-mcp.protocols.memory" (namespace sym))
        (spy sym)))))

;; =============================================================================
;; (1) Session A pins qdrant-stub; Session B registers chroma-stub → throw.
;; =============================================================================

(deftest qdrant-to-chroma-mismatch
  (testing "verify-carto-backend! throws :carto/backend-mismatch + dispatches event"
    ;; Session A — register qdrant-stub, write sentinel via scan-write boundary.
    (reg/register-store! :carto (->StubStore :qdrant-stub))
    (@#'scan/pin-sentinel-if-needed!)
    (is (= :qdrant-stub (get-in (sentinel/read! *sentinel-path*) [:ok :backend]))
        "session A pinned :qdrant-stub")

    ;; Session B — swap registry to chroma-stub; verify must throw.
    (reg/reset-registry!)
    (reg/register-store! :carto (->StubStore :chroma-stub))
    (let [events (atom [])]
      (with-redefs [hcore/resolve-fn (spy-resolve events)]
        (let [data (try (hcore/verify-carto-backend! "test-pid")
                        ::no-throw
                        (catch clojure.lang.ExceptionInfo e (ex-data e)))]
          (is (= :carto/backend-mismatch (:tag data)) "tag :carto/backend-mismatch")
          (is (= :qdrant-stub (:sentinel data)))
          (is (= :chroma-stub (:active data))))
        (is (mismatch-event? @events) ":carto/backend-mismatch event dispatched")))))

(deftest scan-dispatch-mismatch-stamps-error-state
  (testing "run-scan-async! converts a backend mismatch into an :error scan-state stamp"
    (reg/register-store! :carto (->StubStore :qdrant-stub))
    (@#'scan/pin-sentinel-if-needed!)
    (reg/reset-registry!)
    (reg/register-store! :carto (->StubStore :chroma-stub))
    (let [events (atom [])]
      (with-redefs [hcore/resolve-fn         (spy-resolve events)
                    hcore/expand-scope-list  vec]
        (@#'hcore/run-scan-async! ["test-pid"]))
      (let [st (get @hcore/scan-state "test-pid")]
        (is (= :error (:status st)) "scan-state stamped :error, never :running")
        (is (re-find #"backend mismatch" (str (:error st)))
            "mismatch ex-message preserved on the state stamp"))
      (is (mismatch-event? @events) ":carto/backend-mismatch event dispatched"))))

;; =============================================================================
;; (2) Sentinel pre-pinned :chroma-fallback; qdrant-stub addon comes up.
;; =============================================================================

(deftest chroma-to-qdrant-mismatch-via-verify
  (testing "verify-carto-backend! throws when active backend overwrites pin"
    (sentinel/write! *sentinel-path*
                     (sentinel/make-payload {:backend    :chroma-fallback
                                             :collection "carto_test"}))
    (reg/register-store! :carto (->StubStore :qdrant-stub))
    (let [events (atom [])
          data   (try
                   (with-redefs [hcore/resolve-fn (spy-resolve events)]
                     (hcore/verify-carto-backend! "test-pid"))
                   ::no-throw
                   (catch clojure.lang.ExceptionInfo e (ex-data e)))]
      (is (= :carto/backend-mismatch (:tag data)))
      (is (= :chroma-fallback (:sentinel data)) "sentinel backend in ex-data")
      (is (= :qdrant-stub     (:active data))   "active backend in ex-data")
      (is (mismatch-event? @events)             "event dispatched"))))

;; =============================================================================
;; (3) Operator clears sentinel → next verify :ok, pin re-writes new backend.
;; =============================================================================

(deftest operator-clear-and-repin
  (testing "sentinel/clear! → verify :ok → pin re-writes :chroma-stub"
    ;; Reproduce the case-1 mismatch.
    (reg/register-store! :carto (->StubStore :qdrant-stub))
    (@#'scan/pin-sentinel-if-needed!)
    (reg/reset-registry!)
    (reg/register-store! :carto (->StubStore :chroma-stub))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"backend mismatch"
          (hcore/verify-carto-backend! "test-pid"))
        "precondition: mismatch present")

    ;; Operator wipes sentinel.
    (sentinel/clear! *sentinel-path*)

    ;; Verify falls into :sentinel-missing → :ok branch.
    (is (= :ok (hcore/verify-carto-backend! "test-pid"))
        "no sentinel ⇒ first-write-pending → :ok")

    ;; Next scan-write boundary re-pins with the now-active backend.
    (@#'scan/pin-sentinel-if-needed!)
    (is (= :chroma-stub
           (get-in (sentinel/read! *sentinel-path*) [:ok :backend]))
        "sentinel re-pinned with :chroma-stub")))

;; =============================================================================
;; (4) Cold-start divergence: sentinel pinned :qdrant, no live :carto store.
;;     Reproduces the bug per session 20260427112100 — prior session pinned a
;;     backend, JVM restarts with the qdrant addon NOT loaded, every carto
;;     query then goes against a missing slot. verify-carto-startup! must
;;     surface the split-brain instead of letting it nil-mask through to
;;     empty results (the original silent-degraded behavior).
;; =============================================================================

(deftest cold-start-divergence-startup-marks-degraded
  (testing "verify-carto-startup! with sentinel pin + empty registry stamps degraded-state"
    ;; Prior session pinned :qdrant.
    (sentinel/write! *sentinel-path*
                     (sentinel/make-payload {:backend    :qdrant
                                             :collection "carto_test"}))
    ;; Cold restart — NO :carto store registered (qdrant addon not loaded).
    (reg/reset-registry!)
    (hcore/clear-degraded-state!)
    (let [events (atom [])
          result (with-redefs [hcore/resolve-fn (spy-resolve events)]
                   (hcore/verify-carto-startup! "test-pid"))
          deg    (hcore/degraded?)]
      (is (= :carto/store-unavailable (:err result))
          "startup verify reports :carto/store-unavailable, NOT :ok")
      (is (some? deg) "degraded-state is stamped — no silent nil-mask")
      (is (= :carto/store-unavailable (:tag deg)))
      (is (= :qdrant (:sentinel deg)))
      (is (nil? (:active deg)))
      (is (store-unavailable-event? @events)
          ":carto/store-unavailable event dispatched"))))

(deftest cold-start-divergence-non-strict-mode-marks-degraded
  (testing "non-strict mode: verify-carto-backend! does NOT throw, stamps degraded-state"
    (sentinel/write! *sentinel-path*
                     (sentinel/make-payload {:backend    :qdrant
                                             :collection "carto_test"}))
    (reg/reset-registry!)
    (hcore/clear-degraded-state!)
    (let [events (atom [])
          ;; Override config to non-strict to exercise the no-throw branch.
          non-strict-cfg (fn [& _] {:ok {:sentinel-path     *sentinel-path*
                                         :collection-name   "carto_test"
                                         :preferred-backend :qdrant
                                         :strict-mode?      false}})
          result (with-redefs [carto-config/resolve-cartography-config non-strict-cfg
                               hcore/resolve-fn (spy-resolve events)]
                   (hcore/verify-carto-backend! "test-pid"))
          deg    (hcore/degraded?)]
      (is (map? result) "non-strict returns the degraded-state payload, no throw")
      (is (= :carto/store-unavailable (:tag deg))
          "degraded-state captures the divergence tag")
      (is (= :qdrant (:sentinel deg)))
      (is (store-unavailable-event? @events)
          "store-unavailable event dispatched even in non-strict mode"))))

(deftest startup-clears-degraded-when-registry-recovers
  (testing "operator launches addon → verify-carto-startup! clears degraded-state"
    (sentinel/write! *sentinel-path*
                     (sentinel/make-payload {:backend    :qdrant-stub
                                             :collection "carto_test"}))
    ;; First pass: cold start, no registry → degraded.
    (reg/reset-registry!)
    (hcore/clear-degraded-state!)
    (let [events (atom [])]
      (with-redefs [hcore/resolve-fn (spy-resolve events)]
        (hcore/verify-carto-startup! "test-pid"))
      (is (some? (hcore/degraded?)) "first pass marks degraded"))
    ;; Second pass: addon comes up, registry now has matching :carto store.
    (reg/register-store! :carto (->StubStore :qdrant-stub))
    (let [events (atom [])
          result (with-redefs [hcore/resolve-fn (spy-resolve events)]
                   (hcore/verify-carto-startup! "test-pid"))]
      (is (= :ok result) "recovery returns :ok")
      (is (nil? (hcore/degraded?)) "degraded-state cleared after recovery"))))

(deftest spi-registry-resolves-without-hive-mcp-host
  (testing "pin + verify reach the :carto store through hive-spi when the hive-mcp.protocols.memory aliases are absent"
    (let [events   (atom [])
          resolver (spi-only-resolve events)]
      (with-redefs [hcore/resolve-fn    resolver
                    adapters/resolve-fn resolver]
        ;; Session A — pin :qdrant-stub with no host aliases resolvable.
        (reg/register-store! :carto (->StubStore :qdrant-stub))
        (@#'scan/pin-sentinel-if-needed!)
        (is (= :qdrant-stub (get-in (sentinel/read! *sentinel-path*) [:ok :backend]))
            "pin resolved the active backend via hive-spi")

        ;; Session B — swap to chroma-stub; verify must still see a MISMATCH,
        ;; not a false :carto/store-unavailable.
        (reg/reset-registry!)
        (reg/register-store! :carto (->StubStore :chroma-stub))
        (let [data (try (hcore/verify-carto-backend! "test-pid")
                        ::no-throw
                        (catch clojure.lang.ExceptionInfo e (ex-data e)))]
          (is (= :carto/backend-mismatch (:tag data))
              "tag :carto/backend-mismatch (not :carto/store-unavailable)")
          (is (= :qdrant-stub (:sentinel data)))
          (is (= :chroma-stub (:active data))))
        (is (mismatch-event? @events) ":carto/backend-mismatch event dispatched")
        (is (not (store-unavailable-event? @events))
            "no :carto/store-unavailable event")))))
