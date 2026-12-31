;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.file-scope
  "The scope a write to one file belongs to: the caller's explicit scope, else
   the managed project that owns the file, else the file's git root, else its
   directory. Never the server's working directory: a file outside the server's
   project must not be indexed under that project's key."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [malli.core :as m]
            [hive-dsl.result :as r]
            [hive-carto.cartography.config :as config]))

(def Candidates
  "Every scope a write to a file could be filed under, most specific first."
  [:map
   [:explicit {:optional true} [:maybe :string]]
   [:managed {:optional true} [:maybe :string]]
   [:git-root {:optional true} [:maybe :string]]
   [:parent :string]])

(defn pick-scope
  "Pure: the first present candidate, in the order explicit, managed, git-root,
   parent. A blank explicit scope counts as absent."
  [{:keys [explicit managed git-root parent]}]
  (or (when-not (str/blank? explicit) explicit) managed git-root parent))

(m/=> pick-scope [:=> [:cat Candidates] :string])

(defn ancestor-dirs
  "Pure: absolute directory `dir` followed by each of its parents up to the root."
  [dir]
  (->> (iterate #(some-> ^java.io.File % .getParentFile) (io/file dir))
       (take-while some?)
       (mapv str)))

(m/=> ancestor-dirs [:=> [:cat :string] [:vector :string]])

(defn- managed-project
  "The scope id of the hive project that owns `file`, or nil: a linked
   worktree's own `<pid>@<branch>` id inside a worktree. An unmanaged path
   resolves to itself, an absolute path."
  [file]
  (let [pid (:project-id (r/rescue nil (config/resolve-scan-scope file)))]
    (when (and (string? pid) (not (str/starts-with? pid "/"))) pid)))

(defn- git-root
  "The nearest ancestor of `dir` holding a `.git` entry (a directory, or the
   file a linked worktree has), or nil."
  [dir]
  (some #(when (.exists (io/file % ".git")) %) (ancestor-dirs dir)))

(defn write-scope
  "The scope to file a write to absolute path `file` under; see the ns doc.
   An explicit scope is resolved the way every carto scope param is."
  [file explicit]
  (let [parent (str (.getParentFile (.getAbsoluteFile (io/file file))))]
    (if-not (str/blank? explicit)
      (pick-scope {:explicit (config/resolve-scope-or-pwd explicit) :parent parent})
      (pick-scope {:managed  (managed-project file)
                   :git-root (git-root parent)
                   :parent   parent}))))

(defn owning-scope
  "The scope that owns absolute path `file` when the caller named none: the
   managed project, else the git root, else the file's directory. The READ
   side of `write-scope`, so a read and a write of one file agree on its
   scope. Inferring from the file's directory alone missed every unmanaged
   repo (a .git root, no .hive-project.edn): read-file on a file two levels
   down answered an unindexed scope and 0 forms."
  [file]
  (write-scope file nil))

(m/=> owning-scope [:=> [:cat :string] :string])

(m/=> write-scope [:=> [:cat :string [:maybe :string]] :string])
