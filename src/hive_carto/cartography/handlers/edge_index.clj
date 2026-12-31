;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.handlers.edge-index
  "Edge-index verdict for a zero-row callers/callees/implements answer: the
   boundary that probes the edge layer and the project root, then hands both
   to the pure `answer-rows/edge-index-verdict`."
  (:require [clojure.string :as str]
            [hive-dsl.result :refer [rescue]]
            [hive-carto.artisan.carto.read.edge-helpers :as edge-helpers]
            [hive-carto.cartography.config :as config]
            [hive-carto.cartography.scope-path :as scope-path]
            [hive-carto.cartography.handlers.answer-rows :as answer-rows]
            [hive-carto.cartography.scope :as carto-scope]))

(defn- index-root
  "Canonical root of project `pid` as seen from `scope`: the manifest above
   `scope` declaring `pid`, else `config/scope->project-dir` when that is an
   existing directory (its last-resort guess is not), else nil."
  [scope pid]
  (or (carto-scope/ancestor-dir-for-pid scope pid)
      (let [d (config/scope->project-dir pid)]
        (when (and (string? d) (.isDirectory (java.io.File. ^String d)))
          (scope-path/real-path d)))))

(defn edge-index
  "`answer-rows/edge-index-verdict` for an empty answer whose rows were
   filtered by `scope`, else nil (non-empty `rows`)."
  [scope rows]
  (when (empty? rows)
    (let [resolved (config/resolve-scope-or-pwd scope)
          edges?   (edge-helpers/scope-has-edges? resolved)
          root     (when (and (true? edges?) (str/starts-with? (str scope) "/"))
                     (rescue nil (index-root scope (config/canonical-project-id resolved))))]
      (answer-rows/edge-index-verdict
       {:scope scope :edges? edges? :project-dir root}))))

(defn with-edge-index
  "`params` carrying verdict `v` for `attach-result-meta` and `checked-rows`
   (:edge-index, :indexed?, :index-probe, :index-reason, :index-root)."
  [params v]
  (cond-> params
    (some? v) (assoc :edge-index v
                     :indexed? (:indexed? v)
                     :index-probe :edges)
    (:reason v)     (assoc :index-reason (:reason v))
    (:index-root v) (assoc :index-root (:index-root v))))
