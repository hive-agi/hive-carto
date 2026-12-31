;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.relocate.plugin.deps-read
  "Read-only tools.deps manifest probe. Reads committed deps.edn plus optional
   local.deps.edn overrides and normalizes coordinates for the pure deps plane.
   No function in this namespace writes a manifest."
  (:require [clojure.java.io :as io]
            [hive-carto.relocate.port :as port]
            [hive-shape.fs.roots :as roots]))

(def ^:private manifest-specs
  [["deps.edn" :committed]
   ["local.deps.edn" :override]])

(defn- canonical-path [f]
  (try (.getCanonicalPath (io/file f))
       (catch Exception _ (.getAbsolutePath (io/file f)))))

(defn normalize-coordinate
  "Convert a tools.deps coordinate to the closed relocation Coordinate ADT."
  [repo-root coord]
  (cond
    (string? (:local/root coord))
    {:coord/type  :coord/local
     :coord/value (let [f (io/file (:local/root coord))]
                    (canonical-path (if (.isAbsolute f)
                                      f
                                      (io/file repo-root (:local/root coord)))))}

    (string? (:mvn/version coord))
    {:coord/type :coord/mvn :coord/value (:mvn/version coord)}

    (some string? ((juxt :git/url :git/tag :git/sha) coord))
    {:coord/type :coord/git
     :coord/value (into {}
                        (keep (fn [k]
                                (when-let [v (get coord k)]
                                  [k (str v)])))
                        [:git/url :git/tag :git/sha])}

    :else
    {:coord/type :coord/opaque :coord/value (pr-str coord)}))

(defn- dep-maps
  "[alias deps-map] pairs from top-level :deps and alias dependency overlays."
  [manifest]
  (concat
   [[nil (or (:deps manifest) {})]]
   (for [[alias body] (:aliases manifest)
         k [:extra-deps :override-deps :replace-deps :default-deps]
         :let [deps (get body k)]
         :when (map? deps)]
     [alias deps])))

(defn- declarations-in [repo-root filename target]
  (let [path (io/file repo-root filename)]
    (if-let [manifest (and (.isFile path) (roots/read-manifest repo-root filename))]
      (for [[alias deps] (dep-maps manifest)
            [lib coord] deps
            :when (and (symbol? lib) (map? coord))]
        {:dep-decl/lib      lib
         :dep-decl/coord    (normalize-coordinate repo-root coord)
         :dep-decl/target   target
         :dep-decl/manifest (canonical-path path)
         :dep-decl/alias    alias})
      [])))

(defrecord DepsReader []
  port/IDepManifest
  (-declared-deps [_ {:keys [:repo/root]}]
    (->> manifest-specs
         (mapcat (fn [[filename target]]
                   (declarations-in root filename target)))
         distinct
         (sort-by (juxt (comp str :dep-decl/lib)
                        (comp str :dep-decl/target)
                        :dep-decl/manifest
                        (comp str :dep-decl/alias)))
         vec)))

(defn ->deps-reader
  "An IDepManifest backed by deps.edn/local.deps.edn reads."
  []
  (->DepsReader))

(defn- repo-source-roots [root]
  (let [m (roots/read-manifest root "deps.edn")
        ps (:paths m)]
    (when (and (vector? ps) (every? string? ps)) (vec ps))))

(defn discover-sibling-repos
  "Direct siblings of the source repo carrying deps.edn or local.deps.edn.
   Source and target are excluded. Returns RepoRefs; performs no recursive walk."
  [source target]
  (let [source-root (canonical-path (:repo/root source))
        target-root (canonical-path (:repo/root target))
        parent      (.getParentFile (io/file source-root))]
    (if-not (and parent (.isDirectory parent))
      []
      (->> (.listFiles parent)
           (filter #(.isDirectory ^java.io.File %))
           (remove #(#{source-root target-root} (canonical-path %)))
           (filter (fn [dir]
                     (some (fn [[filename _]]
                             (.isFile (io/file dir filename)))
                           manifest-specs)))
           (map (fn [dir]
                  (let [root (canonical-path dir)]
                    {:repo/id           (keyword (.getName ^java.io.File dir))
                     :repo/root         root
                     :repo/source-roots (repo-source-roots root)})))
           (sort-by (comp str :repo/id))
           vec))))
