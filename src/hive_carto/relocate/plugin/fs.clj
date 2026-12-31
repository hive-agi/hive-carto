;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.relocate.plugin.fs
  "IRepoFs realization over the repo's resolved index-roots + java.io + git.

   Sweeps the index-roots WITHOUT any ignore-pred, so ignored-but-referenced
   files stay visible to the closure check. `-source-roots` returns nil for a
   fresh repo with no resolvable roots, which makes the manifest bootstrap
   :create."
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as sh]
            [clojure.string :as str]
            [hive-carto.relocate.port :as port]
            [hive-shape.fs.ops :as file-ops]
            [hive-shape.fs.source-exts :as ext]))

(def ^:private sweepable-exts
  "Extensions swept from the index-roots: the clojure dialects + .edn."
  (conj (set ext/clojure-syntax-exts) ".edn"))

(defn- sweepable? [^java.io.File f]
  (and (.isFile f)
       (some #(str/ends-with? (.getName f) %) sweepable-exts)))

(defn- roots-no-ignore
  "The repo's index-roots (relative dirs), swept WITHOUT an ignore-pred."
  [repo-root]
  (file-ops/resolve-index-roots repo-root {}))

(defn- canonical-path
  "Canonical path of `p`, falling back to its string form when unresolvable."
  [p]
  (try (.getCanonicalPath (io/file (str p))) (catch Exception _ (str p))))

(defn- git-clean-dir?
  "True when `dir` lives inside a git worktree AND its own subtree carries no
   uncommitted change. `git status` is scoped to `dir`, so a committed, clean
   sub-package of a larger repo counts as clean even though it is not the git
   toplevel. A `dir` that is NOT the toplevel must additionally be tracked by
   git, so a fresh dir inside a clean parent — untracked, empty or ignored — is
   never reported clean."
  [dir]
  (let [git (fn [& args] (apply sh/sh "git" "-C" (str dir) args))
        top (str/trim (str (:out (git "rev-parse" "--show-toplevel"))))]
    (boolean
     (when-not (str/blank? top)
       (let [toplevel? (= (canonical-path dir) (canonical-path top))
             tracked   (str (:out (git "ls-files" "--" ".")))
             status    (git "status" "--porcelain" "--" ".")]
         (and (or toplevel? (not (str/blank? tracked)))
              (zero? (long (:exit status)))
              (str/blank? (str (:out status)))))))))

(defrecord FsRepo []
  port/IRepoFs
  (-source-files [_ {:keys [:repo/root]}]
    (->> (roots-no-ignore root)
         (mapcat (fn [rel]
                   (let [dir (io/file root rel)]
                     (when (.isDirectory dir)
                       (filter sweepable? (file-seq dir))))))
         (map #(.getAbsolutePath ^java.io.File %))
         distinct sort vec))
  (-source-roots [_ {:keys [:repo/root]}]
    (let [rs (roots-no-ignore root)]
      (when (seq rs) (vec rs))))
  (-read-file [_ path] (slurp path))
  (-git-clean? [_ {:keys [:repo/root]}]
    (git-clean-dir? root)))

(defn ->fs
  "An IRepoFs over the real filesystem + git."
  []
  (->FsRepo))
