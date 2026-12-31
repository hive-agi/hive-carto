;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.candidate.source-tree
  "Which files under a root are the scope's OWN source, for the candidate
   sweeps (contract density, the static mallify provider) that walk a tree
   and may later write contracts back into what they found.

   clj-kondo hook files are Clojure syntax but not scope source: they run in
   clj-kondo's SCI, which offers `clj-kondo.hooks-api` and nothing else, so a
   `(malli.core/=> ...)` form appended to one breaks the hook silently for the
   repo and for every consumer of its exported config. Both locations are
   pruned: `.clj-kondo/` (local config, hooks, and the `imports/` copies of
   other libraries' exports) and `clj-kondo.exports/` (what a library ships).

   Stratified: `kondo-hook-dir-name?` and `kondo-hook-path?` are pure over
   names; only `files` touches the filesystem."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [malli.core :as m]))

(def kondo-hook-dir-names
  "Directory names whose subtree holds clj-kondo configuration and hooks."
  #{".clj-kondo" "clj-kondo.exports"})

(defn kondo-hook-dir-name?
  "True when a directory NAMED `dir-name` roots clj-kondo configuration."
  [dir-name]
  (contains? kondo-hook-dir-names dir-name))

(defn kondo-hook-path?
  "True when any segment of `path` is a clj-kondo configuration directory,
   i.e. the file lives in a subtree clj-kondo's SCI loads, not the scope's."
  [path]
  (boolean (some kondo-hook-dir-name? (str/split (str path) #"[/\\]"))))

(defn- walkable-dir?
  [^java.io.File f]
  (and (.isDirectory f) (not (kondo-hook-dir-name? (.getName f)))))

(defn files
  "Regular files under `root`, the walk PRUNED at clj-kondo configuration
   directories so their subtrees are never entered. A root that is itself
   such a directory yields nothing."
  [root]
  (let [root (io/file root)]
    (if (kondo-hook-dir-name? (.getName root))
      []
      (->> (tree-seq walkable-dir? #(.listFiles ^java.io.File %) root)
           (filter #(.isFile ^java.io.File %))))))

(m/=> kondo-hook-dir-name? [:=> [:cat [:maybe :string]] :boolean])
(m/=> kondo-hook-path? [:=> [:cat :any] :boolean])
