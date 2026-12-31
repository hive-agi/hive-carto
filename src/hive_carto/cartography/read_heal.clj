;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.read-heal
  "Stale-on-read self-heal for indexed reads (read-form).

   An indexed answer is served from the index as it stands. When the
   staleness probe says the file the answer cites changed on disk since the
   last scan, a background `sync :paths [file]` is kicked once per
   [scope file] (in-flight dedupe), and the answer carries
   :carto/stale-reconciling {:files [...]} so the caller knows it may be
   behind and that a re-read shortly will be fresh.

   L1 pure : heal-plan — staleness marker + in-flight set -> files to sync.
   L2      : maybe-heal! — the effect, every collaborator a port in `ports`:
             :report-fn (scope -> -report map | nil)
             :sync-fn   (params -> any), called on a background thread
             :root-fn   (scope -> root dir | nil)
   Never throws: a probe or sync failure leaves the answer unannotated."
  (:require [hive-carto.cartography.config :as config]
            [hive-carto.cartography.staleness :as staleness]
            [hive-dsl.result :refer [rescue]]
            [hive-spi.log.ports :as log]))

(defn heal-plan
  "Pure. `marker` is a `staleness/answer-marker` result for an answer whose
   absolute files are `answer-files`; `in-flight` the set of [scope file]
   already being synced. Returns the absolute files to sync now (cited by
   the marker, not in flight), possibly empty; [] when the marker is nil or
   names nothing."
  [scope marker answer-files in-flight]
  (let [named (set (:stale-files marker))
        cites (fn [f] (some #(or (= % f) (.endsWith (str f) (str "/" %))) named))]
    (into []
          (comp (filter some?)
                (map str)
                (distinct)
                (filter cites)
                (remove #(contains? in-flight [(str scope) %])))
          answer-files)))

(defonce ^:private in-flight (atom #{}))

(defn- default-sync!
  "Production sync port: the carto `sync` command, resolved lazily so this
   namespace never requires the handler layer."
  [params]
  (when-let [f (requiring-resolve 'hive-carto.cartography.handlers.core/handle-sync)]
    (f params)))

(def default-ports
  "Production collaborators. :sync-fn holds the var so a rebind reaches it."
  {:report-fn (fn [scope] (staleness/-report (staleness/active-probe) scope))
   :sync-fn   #'default-sync!
   :root-fn   (fn [scope] (config/scope->project-dir (config/resolve-scope-or-pwd scope)))})

(defn maybe-heal!
  "If any of `answer-files` is stale in `scope`, kick one background sync
   for those files and return {:files [relative ...] :kicked? bool};
   :kicked? false means a sync for them is already in flight. nil when
   nothing the answer cites is stale or staleness is unknown."
  ([scope answer-files] (maybe-heal! default-ports scope answer-files))
  ([{:keys [report-fn sync-fn root-fn]} scope answer-files]
   (rescue nil
     (let [report (report-fn scope)]
       (when (pos? (long (or (:files-changed report) 0)))
         (let [root   (rescue nil (root-fn scope))
               marker (staleness/answer-marker report answer-files root)]
           (when (seq (:stale-files marker))
             (let [todo (heal-plan scope marker answer-files @in-flight)
                   ks   (mapv #(vector (str scope) %) todo)]
               (when (seq todo)
                 (swap! in-flight into ks)
                 (future
                   (try
                     (sync-fn {:scope (str scope) :paths todo})
                     (catch Throwable t
                       (log/debug t "stale-on-read sync failed" scope todo))
                     (finally
                       (swap! in-flight #(apply disj % ks))))))
               {:files   (:stale-files marker)
                :kicked? (boolean (seq todo))}))))))))
