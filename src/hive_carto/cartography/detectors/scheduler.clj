;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.detectors.scheduler
  "L4 — Tiered async detector sweep.

   Two trigger paths share one bounded executor:

   1. **Event-driven cheap-tier**  (`:carto/detector-sweep-requested` → fire-and-forget,
      emitted alongside `:carto/scan-finished` by the scan completion path)
      All detectors classified `:cheap` in cache.config :detector :tiers
      run for the scope reported by the event. Each invocation goes through
      `detectors.cache/run-detector-cached`, so the cache fills with fresh
      results just after invalidation.

   2. **Cron expensive-tier**  (`ScheduledExecutorService` fixed-rate)
      Every `:expensive-period-ms` (default 15 min) the scheduler walks the
      list of known scopes and runs every `:expensive` detector through the
      cached facade. Idempotent — a hit short-circuits at L3.

   A single `bounded-executor` (size = `:max-concurrency`, default 2)
   ensures the sweep never starves the user-facing MCP path. with-single-flight
   in `detectors.cache` collapses redundant identical computes that arise
   when an MCP call hits a key the sweep is already computing.

   Stratified placement:
   • L1 contract  : config (cheap/expensive partition + period + max conc)
   • L2 mechanism : ScheduledExecutorService + bounded thread pool + future
   • L3 trigger   : hive.events handler + cron tick
   • L4 boundary  : start! / stop! / status

   Lifecycle is process-singleton (defonce); start!/stop! are idempotent."
  (:require [hive.events                                       :as ev]
            [hive-cache.config                       :as cfg]
            [hive-carto.cartography.detectors.cache        :as dc]
            [hive-carto.cartography.detectors.core         :as detectors]
            [hive-spi.log.ports :as log]
            [hive-dsl.result :refer [rescue]]
            [hive-cache.events :as cev]
            [hive-carto.cartography.detectors.findings :as findings])
  (:import [java.util.concurrent
            Executors
            ScheduledExecutorService
            ThreadPoolExecutor
            TimeUnit
            ThreadFactory
            ArrayBlockingQueue
            ThreadPoolExecutor$CallerRunsPolicy]))

;; =============================================================================
;; Config
;; =============================================================================

(def default-opts
  "Scheduler configuration. Override at start! call site if needed.

   :expensive-period-ms — cron period for expensive-tier sweep
                          (default 15 min)
   :scopes              — collection of project-ids the cron walks
                          (default a single seed; see register-scope!)
   :max-concurrency     — bounded executor size (default 2 — keep low so
                          the sweep doesn't starve MCP)
   :queue-capacity      — backpressure: queued tasks beyond this run on
                          caller thread (CallerRunsPolicy) — never drops
   :findings-top-n      — cap on NEW findings per detector per expensive
                          sweep handed to the FindingSink (default 5)"
  {:expensive-period-ms 900000
   :scopes              #{}
   :max-concurrency     2
   :queue-capacity      32
   :findings-top-n      5})

;; =============================================================================
;; State
;; =============================================================================

(defonce ^:private state
  (atom {:running?  false
         :exec      nil          ; bounded ThreadPoolExecutor
         :scheduler nil          ; ScheduledExecutorService
         :scopes    #{}
         :swept     {}           ; scope -> detector corpus version at last expensive sweep
         :findings  {}           ; [scope detector-name] -> finding keys at last complete expensive run
         :opts      nil
         :stats     {:cheap-runs 0 :expensive-runs 0 :errors 0}}))

;; =============================================================================
;; Executor construction
;; =============================================================================

(defn- thread-factory
  "Daemon thread factory with a meaningful name prefix (so jstack output
   is legible during incident triage)."
  [name-prefix]
  (let [counter (atom 0)]
    (reify ThreadFactory
      (newThread [_ runnable]
        (let [t (Thread. ^Runnable runnable
                         (str name-prefix "-" (swap! counter inc)))]
          (.setDaemon t true)
          t)))))

(defn- make-bounded-executor
  "Build a bounded ThreadPoolExecutor with CallerRunsPolicy.
   Backpressure semantics: a flooded queue forces the caller (the cron
   tick or the event handler thread) to run the task itself — slows the
   producer instead of dropping work."
  [{:keys [max-concurrency queue-capacity]}]
  (ThreadPoolExecutor.
   (long max-concurrency)
   (long max-concurrency)
   60 TimeUnit/SECONDS
   (ArrayBlockingQueue. (long queue-capacity))
   (thread-factory "carto-detector-sweep")
   (ThreadPoolExecutor$CallerRunsPolicy.)))

(defn- make-scheduler []
  (Executors/newSingleThreadScheduledExecutor
   (thread-factory "carto-detector-cron")))

;; =============================================================================
;; Tier resolution
;; =============================================================================

(defn- detectors-of-tier
  "Walk the live detector registry and return every detector whose
   resolved tier (config first, footprint hint second — see
   `cache.config/detector-tier`) matches `tier`. Step 1c: detectors
   not explicitly listed in `:tiers` config are auto-classified from
   their declared :footprint instead of vanishing from the sweep. Checkout
   detectors run on explicitly named sources and do not prewarm an index cache."
  [tier]
  (->> (detectors/list-detectors)
       (keep (fn [{:keys [key]}]
               (let [k (keyword key)]
                 (when (and (not= :checkout (:input-source (detectors/get-detector k)))
                            (= tier (cfg/detector-tier k)))
                   k))))
       vec))

;; =============================================================================
;; Sweep work-units
;; =============================================================================

(defn- report-new-findings!
  "Diff a COMPLETE cached-facade result `r` against the key set last seen
   for [scope detector], persist the new set, and emit only NEW rows (top-N
   by confidence) to the installed FindingSink. A :partial result is
   ignored so a truncated run never clears the baseline."
  [detector-kw scope r]
  (when (and (map? r) (not (:partial r)))
    (let [k        [(str scope) (name detector-kw)]
          previous (get-in @state [:findings k])
          top-n    (get-in @state [:opts :findings-top-n] findings/default-top-n)
          {:keys [new seen]} (findings/diff-findings detector-kw previous (:ok r) top-n)]
      (swap! state assoc-in [:findings k] seen)
      (findings/emit! {:scope (str scope) :detector detector-kw :findings new})
      new)))

(defn- sweep-detector!
  "Run one detector through the cached facade. Catches everything — a
   single failing detector must not stop the sweep. An expensive-tier
   result is handed to `report-new-findings!`."
  [tier detector-kw scope]
  (try
    (let [r (dc/run-detector-cached detector-kw {:scope scope})]
      (swap! state update :stats update
             (case tier :cheap :cheap-runs :expensive :expensive-runs)
             (fnil inc 0))
      (when (= :expensive tier)
        (report-new-findings! detector-kw scope r))
      r)
    (catch Throwable t
      (swap! state update-in [:stats :errors] (fnil inc 0))
      (log/debug t "sweep-detector failed" detector-kw scope))))

(defn scope-dirty?
  "Pure: true when `scope` must be swept again — its detector corpus
   `version` differs from the one recorded in `swept` at the last expensive
   sweep, or it was never swept."
  [swept scope version]
  (not= (get swept (str scope)) (str version)))

(defn- submit-sweep!
  "Submit a sweep batch for `scope` and `tier` to the bounded executor.
   One task per detector in the tier — single-flight handles dedup.
   An expensive sweep records the scope's current detector corpus version
   so the cron can tell an unchanged scope from a dirty one."
  [tier scope]
  (when-let [exec (:exec @state)]
    (when (= :expensive tier)
      (swap! state assoc-in [:swept (str scope)]
             (str (cev/current-detector-version scope))))
    (doseq [det-kw (detectors-of-tier tier)]
      (.submit ^ThreadPoolExecutor exec
               ^Runnable (fn [] (sweep-detector! tier det-kw scope))))))

;; =============================================================================
;; Triggers
;; =============================================================================

(defn- on-scan-finished
  "Event handler for :carto/detector-sweep-requested. Submits cheap-tier
   sweep for the project-id reported by the scan-completion payload."
  [_cofx [_ payload]]
  (when-let [scope (some-> payload :project-id str not-empty)]
    (swap! state update :scopes conj scope)
    (submit-sweep! :cheap scope))
  {})

(defn- cron-tick
  "Expensive-tier walker. Runs through every known scope, submitting a
   sweep only for scopes whose detector corpus version moved since their
   last expensive sweep (`scope-dirty?`). An unchanged scope costs nothing."
  []
  (try
    (let [{:keys [scopes swept]} @state]
      (doseq [scope scopes
              :when (scope-dirty? swept scope (cev/current-detector-version scope))]
        (submit-sweep! :expensive scope)))
    (catch Throwable t
      (swap! state update-in [:stats :errors] (fnil inc 0))
      (log/debug t "cron-tick failed"))))

;; =============================================================================
;; Public API
;; =============================================================================

(defn register-scope!
  "Add a scope to the cron walker's scope set. MCP handlers may call
   this when first reaching a new project; idempotent (set semantics)."
  [scope]
  (when-let [s (some-> scope str not-empty)]
    (swap! state update :scopes conj s)
    s))

(defn start!
  "Start the scheduler. Idempotent — calling on a running scheduler is a no-op.

   Returns the resolved opts."
  ([] (start! {}))
  ([opts]
   (let [opts*   (merge default-opts opts)]
     (when-not (:running? @state)
       (let [exec    (make-bounded-executor opts*)
             sched   (make-scheduler)
             period  (long (:expensive-period-ms opts*))]
         ;; Resolve cron-tick through the var at each tick, so a reload of
         ;; this namespace takes effect without restarting the scheduler.
         (.scheduleAtFixedRate ^ScheduledExecutorService sched
                               ^Runnable (fn [] (cron-tick))
                               period period TimeUnit/MILLISECONDS)
         ;; Cache owns :carto/scan-finished. This separate trigger cannot
         ;; overwrite the scope-version invalidation handler.
         (ev/reg-event-fx :carto/detector-sweep-requested on-scan-finished)
         (swap! state assoc
                :running?  true
                :exec      exec
                :scheduler sched
                :scopes    (set (:scopes opts*))
                :swept     {}
                :opts      opts*)))
     opts*)))

(defn stop!
  "Stop the scheduler + cancel pending tasks. Idempotent."
  []
  (when (:running? @state)
    (let [{:keys [^ScheduledExecutorService scheduler
                  ^ThreadPoolExecutor exec]} @state]
      (rescue nil
        (.shutdownNow scheduler))
      (rescue nil
        (.shutdownNow exec))
      (swap! state assoc
             :running?  false
             :exec      nil
             :scheduler nil)))
  nil)

(defn status
  "Diagnostic snapshot. {:running? :scopes :swept :stats :opts}"
  []
  (-> @state
      (select-keys [:running? :scopes :swept :stats :opts])))

(defn trigger-now!
  "Manual immediate sweep — useful for tests + first-touch warmup.

   `tier`  :cheap | :expensive
   `scope` project-id (string)"
  [tier scope]
  (submit-sweep! tier scope))
