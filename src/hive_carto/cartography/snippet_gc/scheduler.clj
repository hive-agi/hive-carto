;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.snippet-gc.scheduler
  "Periodic driver for `hive-carto.cartography.snippet-gc/sweep!`.

   Config (hive-mcp config file, all optional):

     services.carto-store.snippet-gc.enabled?          default true
     services.carto-store.snippet-gc.apply?            default true; false = dry runs only
     services.carto-store.snippet-gc.period-ms         default 21600000 (6 h)
     services.carto-store.snippet-gc.initial-delay-ms  default 600000 (10 min)
     services.carto-store.snippet-gc.max-scopes        default 50 per pass
     services.carto-store.snippet-gc.gone-dirs?        default true; also purge
                                                       absolute-path scopes
                                                       whose directory is gone
     services.carto-store.snippet-gc.vector-store-candidates?  default true; also
                                                       judge the project-ids the
                                                       vector store holds (qdrant
                                                       /facet), not only KG ones
     services.carto-store.snippet-gc.facet-url         default http://localhost:6333
     services.carto-store.snippet-gc.facet-collection  default carto-snippets
     services.carto-store.snippet-gc.idle-days         default 7; report a scope
                                                       whose checkout exists but
                                                       has had no git activity
                                                       and no scan for that
                                                       long; 0 = never judge
     services.carto-store.snippet-gc.evict-idle?       default false; true also
                                                       purges the idle scopes,
                                                       after the dead ones. The
                                                       next scan rebuilds them

   Every purge is archive-first (see `snippet-gc/sweep!`).
   One daemon thread, one pass at a time. start!/stop! are idempotent."
  (:require [hive-carto.resolve :as lazy]
            [hive-carto.cartography.snippet-gc :as gc]
            [hive-spi.log.ports :as log])
  (:import [java.util.concurrent Executors ScheduledExecutorService
            ThreadFactory TimeUnit]))

(def default-opts
  {:enabled?         true
   :apply?           true
   :period-ms        21600000
   :initial-delay-ms 600000
   :max-scopes       50
   :gone-dirs?       true
   :vector-store-candidates? true
   :facet-url        "http://localhost:6333"
   :facet-collection "carto-snippets"
   :idle-days        7
   :evict-idle?      false})

(defn candidate-source
  "The candidate source for `opts`: the KG/scan-state ids, plus, unless
   :vector-store-candidates? is false, the ids the vector store itself holds
   (`snippet-gc/qdrant-facet-source`)."
  [opts]
  (if (false? (:vector-store-candidates? opts))
    (gc/->KgCandidateSource)
    (gc/->UnionCandidateSource
     [(gc/->KgCandidateSource)
      (gc/qdrant-facet-source {:url (:facet-url opts)
                               :collection (:facet-collection opts)})])))

(defonce ^:private state
  (atom {:running? false :scheduler nil :opts nil :last nil :runs 0 :errors 0}))

(defn- host-config [k]
  (when-let [get-val (lazy/try-resolve 'hive-mcp.config.core/get-config-value)]
    (get-val (str "services.carto-store.snippet-gc." (name k)))))

(defn configured-opts
  "default-opts overlaid with the host config values that are present."
  ([] (configured-opts host-config))
  ([lookup]
   (reduce (fn [m k]
             (let [v (lookup k)]
               (if (some? v) (assoc m k v) m)))
           default-opts
           (keys default-opts))))

(def ^:private day-ms 86400000)

(defn- sweep-ports
  "The :liveness and :activity ports of one pass. A caller that brings its own
   :liveness and no :activity gets no idle judgement: the default activity
   port would read this host's checkouts for scopes the caller made up."
  [{:keys [liveness activity]}]
  (if liveness
    {:liveness liveness :activity activity}
    (cond-> (gc/default-ports) activity (assoc :activity activity))))

(defn- pass-report
  "A `gc/sweep!` answer -> the :last entry of `status`."
  [r]
  {:at       (System/currentTimeMillis)
   :dry-run? (:dry-run? r)
   :summary  (:summary r)
   :purged   (mapv :scope-id (remove :error (:purged r)))
   :failed   (mapv :scope-id (filter :error (:purged r)))
   :idle     (mapv (fn [{:keys [scope-id idle-ms]}]
                     {:scope-id scope-id :days (quot idle-ms day-ms)})
                   (get-in r [:plan :idle]))})

(defn run-once!
  "One sweep with `opts` (see default-opts) and optional port overrides
   :candidates / :liveness / :activity / :gone-dir? / :archive-fn / :purge-fn.
   Records the outcome in `status`."
  [opts]
  (try
    (let [r (gc/sweep! (merge (select-keys opts [:archive-fn :purge-fn :clear-state-fn
                                                 :max-scopes])
                              (sweep-ports opts)
                              {:candidates  (or (:candidates opts) (candidate-source opts))
                               :gone-dir?   (or (:gone-dir? opts)
                                                (when (:gone-dirs? opts) gc/gone-dir?))
                               :idle-ms     (* day-ms (or (:idle-days opts) 0))
                               :evict-idle? (true? (:evict-idle? opts))
                               :i-mean-it   (true? (:apply? opts))}))]
      (swap! state #(-> % (update :runs inc) (assoc :last (pass-report r))))
      r)
    (catch Throwable t
      (swap! state update :errors inc)
      (log/warn "carto/snippet-gc: pass failed:" (ex-message t))
      nil)))

(defn- thread-factory []
  (reify ThreadFactory
    (newThread [_ r]
      (doto (Thread. ^Runnable r "carto-snippet-gc")
        (.setDaemon true)))))

(defn start!
  "Start the periodic sweep unless disabled. Idempotent. Returns the opts."
  ([] (start! (configured-opts)))
  ([opts]
   (let [opts (merge default-opts opts)]
     (cond
       (not (:enabled? opts))
       (log/info "carto/snippet-gc: disabled by config")

       (not (:running? @state))
       (let [sched (Executors/newSingleThreadScheduledExecutor (thread-factory))]
         (.scheduleWithFixedDelay ^ScheduledExecutorService sched
                                  ^Runnable (fn [] (run-once! opts))
                                  (long (:initial-delay-ms opts))
                                  (long (:period-ms opts))
                                  TimeUnit/MILLISECONDS)
         (swap! state assoc :running? true :scheduler sched :opts opts)
         (log/info "carto/snippet-gc: scheduled every" (:period-ms opts) "ms,"
                   (if (:apply? opts) "applying" "dry-run"))))
     opts)))

(defn stop!
  "Stop the periodic sweep. Idempotent."
  []
  (when-let [^ScheduledExecutorService s (:scheduler @state)]
    (.shutdownNow s))
  (swap! state assoc :running? false :scheduler nil)
  nil)

(defn status
  "{:running? :opts :last :runs :errors}"
  []
  (select-keys @state [:running? :opts :last :runs :errors]))
