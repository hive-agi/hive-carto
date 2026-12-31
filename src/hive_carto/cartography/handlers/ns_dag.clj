;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.ns-dag
  "Boundary for `carto ns-dag` — collect a repo's ns :require adjacency
   through the relocate IRepoFs / INsLayering ports (reads ns declarations,
   so it works on an unscanned repo) and run the pure query.ns-dag/ns-dag.
   Read-only.

   Params:
     :scope | :directory | :root   project-id or abs path of the repo
     :prefix                       optional ns prefix filter
     :fs :layering                 optional injected port impls (tests)"
  (:require [clojure.string :as str]
            [hive-carto.cartography.config :as config]
            [hive-carto.cartography.handlers.common :as common]
            [hive-carto.cartography.query.ns-dag :as ns-dag]
            [hive-carto.relocate.port :as port]
            [hive-carto.relocate.plugin.fs :as fs]
            [hive-carto.relocate.plugin.layering :as layering]
            [hive-shape.fs.source-exts :as ext]
            [hive-shape.parse :as sparse]))

(defn- resolve-root
  "Absolute repo root for an explicit path or a resolvable scope; nil when
   neither resolves."
  [{:keys [root directory scope]}]
  (or (some-> (or root directory) str not-empty)
      (some-> (config/resolve-scope-or-pwd scope) config/scope->project-dir)))

(defn- ns-file-of
  "[ns-name file] for a clojure-dialect file whose ns declaration parses."
  [fsp file]
  (when (some #(str/ends-with? file %) ext/clojure-syntax-exts-ordered)
    (let [nm (try (:ns-name (sparse/extract-ns-declaration (port/-read-file fsp file)))
                  (catch Throwable _ nil))]
      (when (and nm (not (str/blank? nm))) [nm file]))))

(defn collect-ns-dag
  "Collect the ns adjacency of the resolved repo through the ports and run
   the pure query. Returns the ns-dag map plus :root, or {:error msg}."
  [{:keys [prefix fs layering] :as params}]
  (let [fsp  (or fs (fs/->fs))
        lyr  (or layering (layering/->layering))
        root (resolve-root params)]
    (if (nil? root)
      {:error "Cannot resolve :scope (or :directory) to a directory"}
      (let [repo     {:repo/root root
                      :repo/source-roots (port/-source-roots fsp {:repo/root root})}
            ns-files (into [] (keep #(ns-file-of fsp %)) (port/-source-files fsp repo))
            deps     (port/-ns-deps lyr repo ns-files)]
        (assoc (ns-dag/ns-dag deps (some-> prefix str))
               :root root
               :prefix (some-> prefix str not-empty))))))

(defn handle-ns-dag
  "Namespace dependency DAG of a repo: {:layers :cycles :fan-in :fan-out}.
   Read-only."
  [params]
  (let [res (collect-ns-dag params)]
    (if (:error res)
      (common/error-result (:error res))
      (common/text-result (assoc res :command "ns-dag")))))
