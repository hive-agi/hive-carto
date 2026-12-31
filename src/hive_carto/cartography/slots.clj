;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.slots
  "The ONE seam between hive-carto and the KG slot store.

   Before this namespace, twelve files each named
   `hive-mcp.knowledge-graph.slots/*` in a `requiring-resolve` of their own.
   That is a hard dependency on a specific host wearing the costume of a soft
   one: nothing could substitute a store, so hive-carto could not query its own
   code graph — nor test that it does — without hive-mcp on the classpath.

   Resolution order, per capability:
     1. a host port installed through `runtime.ports` (:kg/slot-query and
        friends) — how a host, a test, or any other embedder injects a store;
     2. the hive-mcp var resolved by name — the historical path, kept so a
        real host needs no configuration to keep working.

   Capability keys are :query, :transact!, :pull-entity and :store; the
   signatures are the host's, unchanged:
     query       [slot q inputs]
     transact!   [slot tx-data]
     pull-entity [slot pattern eid]
     store       [slot]

   `slot-fn` returns nil for an absent capability rather than throwing, so the
   many call sites that branch on availability keep their shape. The
   convenience wrappers do NOT swallow exceptions from an installed store: a
   store that is present and failing is a different fact from no store at all,
   and every existing caller already wraps the effect.

   Shared-store write guard (`*allow-shared-store-writes*`): in a JVM started
   with `-Dhive.carto.test=true` — the :test alias, and nothing in production —
   the host's :transact! is returned WRAPPED, and a write to a guarded slot
   (:carto) THROWS `:carto/shared-store-write-refused` instead of landing in
   the shared code graph. An installed `runtime.ports` transact port, or a
   host that already has the slot overridden, answers normally: those are the
   isolation fixtures the guard exists to send callers to. The refusal is a
   throw, never a quiet nil, because every write caller reads a returned value
   as a landed tx-report."
  (:require [hive-carto.runtime.ports :as ports]
            [hive-dsl.result :refer [rescue]]
            [hive-spi.log.ports :as log]))

(def ^:private host-vars
  "The hive-mcp vars each capability falls back to."
  {:query       'hive-mcp.knowledge-graph.slots/query
   :transact!   'hive-mcp.knowledge-graph.slots/transact!
   :pull-entity 'hive-mcp.knowledge-graph.slots/pull-entity
   :store       'hive-mcp.knowledge-graph.slots/store})

(def port-keys
  "Capability -> the `runtime.ports` key that overrides its host var.

   Deliberately NOT `:kg/query`: that port is already installed with a
   [slot query] signature (cartography.scope reads it that way). These carry
   the host's own arities, so they are a different capability and get
   different keys."
  {:query       :kg/slot-query
   :transact!   :kg/slot-transact!
   :pull-entity :kg/slot-pull-entity
   :store       :kg/slot-store})

(def ^:dynamic *allow-shared-store-writes*
  "May a write reach the SHARED, host-owned store of a guarded slot?

   false when this JVM was started with `-Dhive.carto.test=true` — the
   property deps.edn's :test alias sets and no production process does — so
   isolation is the DEFAULT for tests and opt-out, not opt-in. true whenever
   the property is absent, which keeps every real host's write path unchanged.

   Rebind to true around a write that is meant to reach the real store."
  (not (Boolean/parseBoolean (System/getProperty "hive.carto.test" "false"))))

(def ^:private guarded-slots
  "Slots whose SHARED store a test JVM must not write to or open."
  #{:carto})

(def ^:private guarded-capabilities
  "Capabilities a test JVM may not take against a guarded slot's SHARED store.

   :transact! writes it. :store hands out the live connection itself, and
   OPENING that connection is already an effect: it is what auto-migrated the
   shared 0.10.18 Datalevin store from a test run. :query and :pull-entity are
   left alone here; the test JVM's user.home redirect keeps them off the live
   path."
  #{:transact! :store})

(defn guarded?
  "Pure decision: must a test JVM refuse `capability` on `slot`?

   True only for a guarded capability on a guarded slot that the host has
   NOT isolated already."
  [capability slot isolated?]
  (and (contains? guarded-capabilities capability)
       (contains? guarded-slots slot)
       (not isolated?)))

(defn- host-fn
  "The hive-mcp var implementing capability `k`, or nil when no host owning
   the slots is on this classpath."
  [k]
  (when-let [sym (get host-vars k)]
    (rescue nil (requiring-resolve sym))))

(defn- host-slot-overrides
  "The host's slot-override var (deref-able to a slot -> store map), or nil
   when this classpath has no host exposing one."
  []
  (rescue nil (requiring-resolve 'hive-mcp.knowledge-graph.slots/*slot-overrides*)))

(defn- slot-isolated-by-host?
  "True when the HOST has already routed `slot` at a substitute store — what
   the :carto isolation fixture binds when a host IS on the classpath.

   Every unreadable case answers FALSE: a slot that cannot be SHOWN isolated
   counts as shared, so 'cannot tell' takes the refusing branch."
  [slot]
  (boolean (rescue false (contains? (deref (host-slot-overrides)) slot))))

(def ^:private refusal-remedy
  (str "Wrap the test in the :carto isolation "
       "fixture (hive-carto.cartography.test-support.carto-isolation), "
       "or in carto-sandbox for a scanned tree; both install an "
       "in-memory store (test-support.mem-slot) this guard defers to. "
       "To reach the real store on purpose, rebind "
       "hive-carto.cartography.slots/*allow-shared-store-writes* "
       "to true."))

(defn- refuse-shared-write!
  "Throw `:carto/shared-store-write-refused` for `slot`, naming the isolation
   fixtures that make the write legal. NEVER returns — no caller may read a
   refusal as a tx-report."
  [slot tx-data]
  (let [msg (str "carto: refusing a write of " (count tx-data) " row(s) to the "
                 "SHARED " slot " store — this JVM runs with "
                 "-Dhive.carto.test=true. " refusal-remedy)]
    (log/error msg)
    (throw (ex-info msg {:error      :carto/shared-store-write-refused
                         :slot       slot
                         :capability :transact!
                         :rows       (count tx-data)
                         :remedy     #{:carto-isolation :carto-sandbox}}))))

(defn- refuse-shared-open!
  "Throw `:carto/shared-store-open-refused` for `slot`: a test JVM asked for
   the live connection of the SHARED store. Same ex-data shape as
   `refuse-shared-write!`. NEVER returns — no caller may read a refusal as a
   connection."
  [slot]
  (let [msg (str "carto: refusing to open the SHARED " slot " store — this "
                 "JVM runs with -Dhive.carto.test=true, and opening a live "
                 "store can migrate it. " refusal-remedy)]
    (log/error msg)
    (throw (ex-info msg {:error      :carto/shared-store-open-refused
                         :slot       slot
                         :capability :store
                         :remedy     #{:carto-isolation :carto-sandbox}}))))

(defn- guard-transact
  "Wrap host transactor `tx!` so a write to a guarded slot's SHARED store
   throws instead of landing. Any other slot, and any slot the host has
   isolated, passes straight through to `tx!` with its arguments unchanged."
  [tx!]
  (fn guarded-transact! [slot & args]
    (if (guarded? :transact! slot (slot-isolated-by-host? slot))
      (refuse-shared-write! slot (first args))
      (apply tx! slot args))))

(defn- guard-store
  "Wrap the host's store accessor `store-fn` so asking for a guarded slot's
   SHARED connection throws instead of opening it. Any other slot, and any
   slot the host has isolated, passes straight through."
  [store-fn]
  (fn guarded-store [slot & args]
    (if (guarded? :store slot (slot-isolated-by-host? slot))
      (refuse-shared-open! slot)
      (apply store-fn slot args))))

(def ^:private guard-wrappers
  "Capability -> the wrapper that arms its shared-store guard."
  {:transact! #'guard-transact
   :store     #'guard-store})

(do
  (defonce ^:dynamic *graph-write-state* (atom {}))
  (def ^:dynamic *graph-write-timeout-ms* 10000)

  (defonce ^:private graph-probes
    (delay (java.util.concurrent.Executors/newSingleThreadScheduledExecutor
            (reify java.util.concurrent.ThreadFactory
              (newThread [_ r]
                (doto (Thread. r "carto-graph-probe") (.setDaemon true)))))))

  (defn graph-write-health
    "Nonblocking snapshot of the :carto slot's last write and outage, in epoch ms."
    []
    (select-keys @*graph-write-state* [:last-write-at :stuck-since]))

  (defn check-graph-write!
    "Fail before doing projection work when the graph writer is stuck."
    []
    (when-let [since (:stuck-since (graph-write-health))]
      (throw (ex-info "Carto graph store :carto is stuck; projection stays owed"
                      {:error :carto/graph-store-stuck :slot :carto :since since}))))

  (defn- run-graph-write! [f args job]
    ;; Keep ownership until the adapter really returns. Never cancel a native
    ;; write or start another one behind the same mutex. A platform thread
    ;; keeps LMDB begin/commit on one OS thread.
    (let [state *graph-write-state*
          complete! (fn [result]
                      (let [now (System/currentTimeMillis)]
                        (swap! state
                               (fn [s]
                                 (if (and (identical? job (:job s)) (not (:stuck-since s)))
                                   (cond-> (dissoc s :job)
                                     (not (:thrown result)) (assoc :last-write-at now))
                                   s)))
                        (deliver job result)))
          run (bound-fn []
                (complete! (try {:ok (apply f :carto args)}
                                (catch Throwable t {:thrown t}))))]
      (try
        (.start (doto (Thread. ^Runnable run "carto-graph-write") (.setDaemon true)))
        (catch Throwable t (complete! {:thrown t})))))

  (defn probe-graph-write!
    "Check the outstanding write. Its late success is proof of recovery.
     Never enter the adapter again while it still owns the slot."
    [wait-ms]
    (let [state *graph-write-state*
          {:keys [job stuck-since] :as s} @state]
      (if-not stuck-since
        :ready
        (let [result (deref job wait-ms ::pending)]
          (cond
            (= ::pending result) :stuck
            (:thrown result) :failed
            (compare-and-set! state s (dissoc s :job :stuck-since)) :ready
            :else :stuck)))))

  (defn- schedule-graph-probe! [f]
    (let [check (bound-fn []
                  (case (probe-graph-write! 0)
                    :ready nil
                    :stuck (schedule-graph-probe! f)
                    :failed
                    (let [state *graph-write-state*
                          {:keys [job stuck-since] :as s} @state
                          retry (promise)]
                      ;; Only a completed failure permits a fresh probe.
                      (when (and stuck-since (realized? job)
                                 (compare-and-set! state s (assoc s :job retry)))
                        (run-graph-write! f [[]] retry))
                      (schedule-graph-probe! f))))]
      (.schedule ^java.util.concurrent.ScheduledExecutorService @graph-probes
                 ^Runnable check 60 java.util.concurrent.TimeUnit/SECONDS)))

  (defn- timeout-graph-write! [state job f]
    (let [now (System/currentTimeMillis)
          [before _] (swap-vals! state
                                 (fn [s]
                                   (if (and (identical? job (:job s)) (not (:stuck-since s)))
                                     (assoc s :stuck-since now)
                                     s)))]
      (when (and (identical? job (:job before)) (not (:stuck-since before)))
        (schedule-graph-probe! f))
      (throw (ex-info "Timed out writing the :carto graph store; projection stays owed"
                      {:error :carto/graph-write-timeout :slot :carto}))))

  (defn- bounded-transact [f]
    (fn [slot & args]
      (if (not= :carto slot)
        (apply f slot args)
        (let [state *graph-write-state*]
          (loop []
            (let [{:keys [job stuck-since] :as s} @state
                  pending (or job (promise))]
              (cond
                stuck-since
                (throw (ex-info "Carto graph store :carto is stuck; projection stays owed"
                                {:error :carto/graph-store-stuck :slot :carto :since stuck-since}))
                (and (nil? job) (not (compare-and-set! state s (assoc s :job pending))))
                (recur)
                :else
                (do
                  (when-not job (run-graph-write! f args pending))
                  (let [result (deref pending *graph-write-timeout-ms* ::pending)]
                    (cond
                      (= ::pending result) (timeout-graph-write! state pending f)
                      job (recur)
                      (:thrown result) (throw (:thrown result))
                      :else (:ok result))))))))))))

(defn slot-fn
  "The fn implementing capability `k`, or nil when nothing provides it.

   An injected port wins over the host var, so a test or an alternative
   embedder can substitute a store without the host present.

   With `*allow-shared-store-writes*` false the host's :transact! and :store
   come back WRAPPED: a write to, or an open of, a guarded slot (:carto) throws
   (`:carto/shared-store-write-refused` / `:carto/shared-store-open-refused`)
   instead of reaching the shared store, unless the host has that slot
   overridden already. Absence still reads as nil — the guard wraps a provider
   that exists, it never manufactures one."
  [k]
  (when-let [f (or (ports/port (get port-keys k))
                   (when-let [f (host-fn k)]
                     (if-let [wrap (and (not *allow-shared-store-writes*) (get guard-wrappers k))]
                       (wrap f)
                       f)))]
    (if (= k :transact!) (bounded-transact f) f)))

(defn available?
  "True when capability `k` has a provider."
  [k]
  (some? (slot-fn k)))

(defn missing
  "The subset of `ks` (default: every capability) with no provider."
  ([] (missing (keys host-vars)))
  ([ks] (into #{} (remove available?) ks)))

(defn query
  "Run datalog `q` against `slot`, with optional `inputs` bound after the DB.
   nil when no store provides :query. Exceptions from a present store
   propagate."
  ([slot q] (query slot q nil))
  ([slot q inputs]
   (when-let [f (slot-fn :query)]
     (if (seq inputs)
       (f slot q (vec inputs))
       (f slot q)))))

(defn transact!
  "Transact `tx-data` into `slot`. nil when no store provides :transact!.

   Throws `:carto/shared-store-write-refused` when the shared-store write
   guard is armed and `slot` would reach the host's shared store — see
   `*allow-shared-store-writes*`. A refused write NEVER returns a value: nil
   here means 'no store at all', and only that."
  [slot tx-data]
  (when-let [f (slot-fn :transact!)]
    (f slot tx-data)))

(defn pull-entity
  "Pull `pattern` for `eid` from `slot`. nil when no store provides
   :pull-entity."
  [slot pattern eid]
  (when-let [f (slot-fn :pull-entity)]
    (f slot pattern eid)))
