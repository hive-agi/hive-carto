;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.write-scope
  "The scope a write command implies when its target is an ABSOLUTE file.

   An absolute :file already names the project it lives in: the nearest
   ancestor directory holding a project marker. Deriving the scope from it
   is not a guess at the server's working directory, which is what the
   explicit-scope guard on write commands exists to refuse.

   Strata: `nearest-root` is pure over an injected `marker?` probe;
   `file-project-root` binds it to the filesystem; `with-file-scope` is the
   params-level facade."
  (:require [clojure.string :as str]))

(def root-markers
  "Entries whose presence makes a directory a project root, any of them."
  ["deps.edn" ".hive-project.edn" ".git"])

(defn- ancestors-of
  "Parent directories of `path`, nearest first. Pure: path arithmetic only,
   no filesystem access."
  [path]
  (->> (.getParent (java.io.File. ^String path))
       (iterate #(when % (.getParent (java.io.File. ^String %))))
       (take-while some?)))

(defn nearest-root
  "The nearest ancestor directory of absolute `path` for which
   `(marker? dir marker)` holds for some `root-markers` entry, or nil.
   Pure given a pure `marker?`. A relative or blank path is nil."
  [marker? path]
  (when (and (string? path) (.startsWith ^String path "/"))
    (some (fn [dir] (when (some #(marker? dir %) root-markers) dir))
          (ancestors-of path))))

(defn- marker-on-disk?
  "True when `dir`/`marker` exists as a file or directory (a worktree's
   .git is a file)."
  [dir marker]
  (.exists (java.io.File. ^String dir ^String marker)))

(defn file-project-root
  "Project root of absolute `file` on disk, or nil."
  [file]
  (nearest-root marker-on-disk? file))

(defn- first-files-entry
  "The first entry of a `:files` param (a vector of paths, or one path or
   glob string), or nil. A glob names the project of its leading directory,
   so its metacharacters never reach the root walk."
  [files]
  (let [entry (cond (string? files)     files
                    (sequential? files) (first files)
                    :else               nil)]
    (when (string? entry)
      (if-let [i (some-> (re-find #"[*?\[{]" entry) (->> (str/index-of entry)))]
        (subs entry 0 i)
        entry))))

(defn with-file-scope
  "params with :scope set to the project root of its absolute :file (or
   :file-path, or the first entry of :files) when one is found; params
   unchanged otherwise. The caller decides WHEN to apply it (only when no
   explicit scope was given). `root-of` (file -> root or nil) defaults to
   `file-project-root`."
  ([params] (with-file-scope file-project-root params))
  ([root-of params]
   (let [f    (or (:file params) (:file-path params) (first-files-entry (:files params)))
         root (when (string? f) (root-of f))]
     (if root
       (assoc params :scope root)
       params))))
