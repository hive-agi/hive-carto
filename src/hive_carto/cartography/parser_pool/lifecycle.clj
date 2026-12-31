;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.parser-pool.lifecycle
  "Singleton parser-pool lifecycle.

   The pool lives one-per-JVM; scan-project! shares it across calls so
   parser warmth carries between scans. `start!` is idempotent — repeated
   calls return the existing pool. `stop!` drains gracefully.

   Wires the canonical outline + signature fns from `hive-carto.structural`
   and `scan.digest` so workers don't need to know about cartography
   internals."
  (:require [hive-spi.log.ports :as log]
            [hive-carto.cartography.parser-pool.pool :as pool]
            [hive-carto.cartography.parser-pool.protocol :as p]
            [hive-carto.cartography.scan.outline-cache :as outline-cache]))

;; =============================================================================
;; Lazy fn resolution (mirrors scan/resolve-fn pattern; avoids cycles)
;; =============================================================================

(defn- resolve-fn [sym]
  (try
    (requiring-resolve sym)
    (catch Exception e
      (log/warn "parser-pool/lifecycle: cannot resolve" sym (ex-message e))
      nil)))

(defn- canonical-outline-fn
  "Var of the canonical outline fn: {:file path} -> outline-map / nil / {:error str}.
   Takes the scan's cached outline when a full scan already outlined the file
   (its kondo pass does, for caller attribution); outside a scan it is
   structural/outline unchanged. See scan.outline-cache."
  []
  #'outline-cache/take-outline)

(defn- canonical-signature-fn []
  (or (resolve-fn 'hive-carto.cartography.scan.digest/form->signature)
      (throw (ex-info "scan/form->signature unavailable" {}))))

;; =============================================================================
;; Singleton
;; =============================================================================

(defonce ^:private pool-state (atom nil))

(defn- live?
  "True iff `p` is a non-nil pool whose class still satisfies the *current*
   `IParserPool` protocol var. After a `defprotocol` reload the live record
   instance is orphaned (same name, different protocol var), so `satisfies?`
   returns false even though the field is non-nil — that's the trigger to
   rebuild."
  [p]
  (and (some? p) (satisfies? p/IParserPool p)))

(defn- best-effort-drain!
  "Drain a possibly-orphaned pool. The drain path itself routes through the
   protocol, so on a stale instance it throws — swallow that, then null out
   the singleton so callers rebuild."
  [p]
  (try (p/drain! p)
       (catch Throwable e
         (log/debug "parser-pool/lifecycle: stale-pool drain failed (expected after protocol reload):"
                    (ex-message e)))))

(defn start!
  "Start the singleton pool if not already running. Returns the pool.
   Optional opts override defaults (`:worker-count`, `:buffer-size`).

   Self-heals after a `defprotocol IParserPool` reload: if the cached
   instance no longer satisfies the current protocol var (orphan from a
   REPL refresh), it is best-effort drained and replaced."
  ([] (start! {}))
  ([opts]
   (let [cached @pool-state]
     (if (live? cached)
       cached
       (do
         (when cached
           (log/warn "parser-pool/lifecycle: cached pool no longer satisfies IParserPool"
                     "(protocol reload?) — rebuilding")
           (best-effort-drain! cached)
           (reset! pool-state nil))
         (let [outline-fn   (canonical-outline-fn)
               signature-fn (canonical-signature-fn)
               p (pool/make-pool (merge {:outline-fn   outline-fn
                                         :signature-fn signature-fn}
                                        opts))]
           (if (compare-and-set! pool-state nil p)
             p
             ;; lost the race — drain ours, return the winner
             (do (p/drain! p)
                 @pool-state))))))))

(defn pool
  "Return the running pool or nil. Does not start.
   Returns nil if the cached pool was orphaned by a protocol reload —
   callers should route through `start!` for the self-heal path."
  []
  (let [p @pool-state]
    (when (live? p) p)))

(defn running?
  "True iff a live (non-orphaned) pool is cached."
  [] (live? @pool-state))

(defn stop!
  "Drain the singleton pool. Idempotent. Returns final stats or nil.
   If the cached instance was orphaned by a protocol reload the drain
   route throws; we swallow that and clear the singleton anyway."
  []
  (when-let [p @pool-state]
    (let [final (if (live? p)
                  (p/drain! p)
                  (do (best-effort-drain! p) nil))]
      (reset! pool-state nil)
      (log/info "parser-pool stopped" final)
      final)))

;; =============================================================================
;; Convenience: warm + dispatch
;; =============================================================================

(defn ensure-started!
  "Idempotent warmup hook. Cold-scan path calls this before phase-1 so
   the pool is ready when files start arriving."
  []
  (start!))