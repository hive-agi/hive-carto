;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.detectors.coverage
  "Scope-wide detector coverage over source files and stored file hashes."
  (:require [clojure.java.io :as io]
            [clojure.set :as set]
            [hive-carto.cartography.config :as config]
            [hive-carto.cartography.query :as query]
            [hive-carto.cartography.read-model :as read-model]
            [hive-carto.cartography.scan.discovery :as discovery]
            [hive-carto.cartography.worktree :as wt]
            [hive-carto.cartography.worktree.file-mask :as file-mask]
            [hive-dsl.bounded-atom :as ba]
            [hive-dsl.result :as r]
            [hive-shape.fs.roots :as roots]
            [hive-weave.pool :as pool])
  (:import (java.io File)
           (java.nio.file Files FileVisitOption Path)
           (java.util.concurrent Future TimeUnit TimeoutException)))

(def default-threshold 0.9)

(defn coverage
  "Compare distinct indexed paths with on-disk source paths. An empty source set has ratio 1.0."
  [indexed-files on-disk-files threshold]
  (let [on-disk (set on-disk-files)
        indexed (count (set/intersection (set indexed-files) on-disk))
        expected (count on-disk)
        ratio (if (zero? expected) 1.0 (/ (double indexed) expected))]
    {:indexed indexed :expected expected :ratio ratio :partial? (< ratio threshold)}))

(defn- clojure-sources-under [^File root]
  (when (.isDirectory root)
    (with-open [paths (Files/walk (.toPath root) (make-array FileVisitOption 0))]
      (into #{}
            (comp (map (fn [^Path p] (.toFile p)))
                  (filter (fn [^File f]
                            (and (re-find #"\.clj[cs]?$" (.getName f)) (.isFile f))))
                  (map (fn [^File f] (.getAbsolutePath f))))
            (iterator-seq (.iterator paths))))))

(defn- source-files [project-dir]
  (when-not (and project-dir (.isDirectory (io/file project-dir)))
    (throw (ex-info (str "Project directory is unavailable: " (or project-dir "unresolved"))
                    {:project-dir project-dir})))
  (let [project-dir (.getCanonicalPath (io/file project-dir))
        ^Path root (.toPath (io/file project-dir))
        paths (or (:paths (roots/read-deps-edn project-dir)) ["src"])
        _ (when-not (sequential? paths)
            (throw (ex-info "deps.edn :paths must be sequential"
                            {:project-dir project-dir})))
        ignore? (config/ignore-pred project-dir)
        candidates (into #{}
                         (mapcat (fn [^String path]
                                   (let [dir (.normalize (.resolve root path))]
                                     (when (.startsWith dir root)
                                       (clojure-sources-under (.toFile dir))))))
                         (roots/expand-roots project-dir paths))]
    (into #{}
          (remove #(ignore? (config/project-rel-path project-dir %)))
          (discovery/scope-files-or-unmasked project-dir candidates))))

(defn- indexed-files [project-id worktree]
  (let [paths (keys (query/get-stored-hashes {:scope project-id}))]
    (if-not worktree
      paths
      (let [{:keys [main-dir worktree-dir]} worktree
            {:keys [changed untracked]} (file-mask/cached-delta main-dir worktree-dir)
            delta (into (set changed) untracked)]
        (keep (fn [path]
                (if-let [rel (file-mask/relative-path main-dir path)]
                  (when-not (contains? delta rel)
                    (wt/rebase-path main-dir worktree-dir path))
                  path))
              paths)))))

(defn- measure-scope [scope]
  (let [generation (read-model/generation-snapshot)
        {:keys [project-id project-dir worktree]} (config/resolve-scan-scope scope)
        pids (distinct [project-id (wt/parent-of project-id)])
        expected (source-files project-dir)]
    {:pids pids
     :generation (read-model/generation-token generation pids)
     :coverage (coverage (when (seq expected) (indexed-files project-id worktree))
                         expected default-threshold)}))

(defonce ^:private scope-cache
  (ba/bounded-atom {:max-entries 128 :ttl-ms 300000 :eviction-policy :lru}))

(defonce ^:private coverage-pool
  (delay (pool/make-pool {:name "carto-detector-coverage" :size 2
                         :queue-capacity 16 :rejection :abort})))

(def ^:dynamic *wait-ms* 200)

(defn- current? [{:keys [pids generation error]}]
  (or (some? error) (= generation (read-model/generation-token pids))))

(defn- measurement-result [scope]
  (try
    (measure-scope scope)
    (catch Throwable t
      {:error (or (not-empty (ex-message t)) (.getName (class t)))})))

(defn- task-for [scope expired]
  (locking scope-cache
    (let [held (ba/bget scope-cache scope)]
      (if (and held (not (identical? held expired)))
        held
        (let [task (pool/submit! @coverage-pool #(measurement-result scope))]
          (ba/bput! scope-cache scope task)
          task)))))

(defn- await-measurement [^Future task timeout-ms]
  (r/guard TimeoutException nil
    (.get task (long timeout-ms) TimeUnit/MILLISECONDS)))

(defn scope-coverage
  "Return a coverage map, {:error reason} for a failed measurement, or nil when
   no current result is ready. Waits up to `*wait-ms*` (default 200 ms)."
  [scope]
  (r/guard java.util.concurrent.RejectedExecutionException nil
    (let [^Future task (task-for scope nil)
          ready? (.isDone task)
          measurement (await-measurement task *wait-ms*)]
      (cond
        (nil? measurement) nil
        (current? measurement) (or (:coverage measurement) measurement)
        :else (let [fresh (await-measurement (task-for scope task) (if ready? *wait-ms* 0))]
                (when (and fresh (current? fresh))
                  (or (:coverage fresh) fresh)))))))
