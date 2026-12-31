;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.worktree.registry
  "Git's own registry of a main checkout's linked worktrees, as a PORT.

   Whether a worktree scope may retire is a question only git can answer:
   a directory that is briefly absent (an unmounted volume, an `mv` in
   progress, a disconnected disk) is still a registered worktree while its
   admin entry `<main>/.git/worktrees/<name>` exists. A disk probe cannot
   tell those apart from a removed checkout, so retirement reads this
   registry instead (review finding 1 on fix/carto-scan-universe).

   STRATIFICATION
     Domain    `parse-porcelain` (pure): `git worktree list --porcelain`
               text -> [RegisteredWorktree ...].
     Port      `IWorktreeRegistry`: the registered worktrees of a main
               checkout, as a hive-dsl Result.
     Boundary  `GitWorktreeRegistry` runs git through an injected `git-fn`.
               A git that cannot answer is an ERROR, never an empty
               registry: an empty registry would read as 'every worktree
               was pruned'."
  (:require [clojure.string :as str]
            [hive-dsl.result :as r]
            [malli.core :as m]))

(def RegisteredWorktree
  "One worktree git still registers for a main checkout. `:path` is the
   worktree directory git recorded (it may be absent from disk); `:branch`
   is the short branch name, nil when detached; `:locked?` and `:prunable?`
   are git's own annotations."
  [:map
   [:path :string]
   [:head {:optional true} [:maybe :string]]
   [:branch [:maybe :string]]
   [:locked? :boolean]
   [:prunable? :boolean]])

(defn- line-value
  "The text after `prefix` on `line`, or nil when the line does not start
   with it."
  [line prefix]
  (when (str/starts-with? line prefix)
    (subs line (count prefix))))

(defn- stanza->worktree
  "One porcelain stanza (its lines) -> RegisteredWorktree, or nil when the
   stanza names no worktree."
  [lines]
  (when-let [path (some #(line-value % "worktree ") lines)]
    {:path      path
     :head      (some #(line-value % "HEAD ") lines)
     :branch    (some #(some-> (line-value % "branch ") (line-value "refs/heads/")) lines)
     :locked?   (boolean (some #(or (= % "locked") (str/starts-with? % "locked ")) lines))
     :prunable? (boolean (some #(or (= % "prunable") (str/starts-with? % "prunable ")) lines))}))

(defn parse-porcelain
  "`git worktree list --porcelain` output -> [RegisteredWorktree ...], in
   the order git listed them. Stanzas are separated by blank lines; the first
   stanza is the main checkout itself. Pure; no pattern is compiled."
  [text]
  (->> (str/split-lines (str text))
       (partition-by str/blank?)
       (remove #(every? str/blank? %))
       (keep stanza->worktree)
       vec))

(defprotocol IWorktreeRegistry
  "Git's registry of the linked worktrees of a main checkout."
  (registered-worktrees [this main-dir]
    "Result: (ok [RegisteredWorktree ...]) for `main-dir`, or
     (err :worktree/registry-unavailable {...}) when git cannot answer.")
  (admin-worktree-dirs [this main-dir]
    "Result: (ok #{worktree-dir ...}), the directories that still own an
     admin entry `<main>/.git/worktrees/<name>` (read from each entry's
     `gitdir` file, canonical), or (err :worktree/registry-unavailable
     {...}) when the admin area cannot be read."))

(defn- canonical-path [p]
  (.getCanonicalPath (java.io.File. (str p))))

(defn read-admin-dirs
  "Boundary: the worktree directories `<main>/.git/worktrees/*/gitdir` name
   (the parent of the recorded `.git` path), canonical. An absent
   `.git/worktrees` directory answers #{}: no linked worktree is
   registered. A main checkout without a `.git` DIRECTORY is not
   readable here and answers nil.

   An admin entry whose `gitdir` file is missing or unreadable is still an
   admin entry (D1: present means deferred, never absent). Which directory it
   owns cannot be read, so the admin area is UNREADABLE and the answer is
   nil: the registry reports an error and nothing is retired."
  [main-dir]
  (let [git-dir (java.io.File. (str main-dir) ".git")
        admin   (java.io.File. git-dir "worktrees")]
    (cond
      (not (.isDirectory git-dir)) nil
      (not (.isDirectory admin))   #{}
      :else
      (let [dirs (map (fn [^java.io.File entry]
                        (let [gitdir (java.io.File. entry "gitdir")]
                          (if (.isFile gitdir)
                            (or (some-> (str/trim (slurp gitdir))
                                        (java.io.File.)
                                        (.getParentFile)
                                        (canonical-path))
                                ::unreadable)
                            ::unreadable)))
                      (filter #(.isDirectory ^java.io.File %) (.listFiles admin)))]
        (when-not (some #{::unreadable} dirs)
          (set dirs))))))

(defrecord GitWorktreeRegistry [git-fn admin-fn]
  IWorktreeRegistry
  (registered-worktrees [_ main-dir]
    (let [{:keys [exit out err]} (r/rescue {:exit -1 :out "" :err "git-fn threw"}
                                   (git-fn main-dir ["worktree" "list" "--porcelain"]))]
      (if (= 0 exit)
        (r/ok (mapv #(update % :path canonical-path) (parse-porcelain out)))
        (r/err :worktree/registry-unavailable
               {:main-dir (str main-dir) :exit exit :message (str/trim (str err))}))))
  (admin-worktree-dirs [_ main-dir]
    (let [dirs (r/rescue nil (admin-fn main-dir))]
      (if (set? dirs)
        (r/ok dirs)
        (r/err :worktree/registry-unavailable
               {:main-dir (str main-dir) :message "admin entries unreadable"})))))

(defn git-registry
  "The git-backed registry over `git-fn` ((dir args) -> {:exit :out :err})
   and `admin-fn` ((main-dir) -> #{dir} | nil, default `read-admin-dirs`)."
  ([git-fn] (git-registry git-fn read-admin-dirs))
  ([git-fn admin-fn] (->GitWorktreeRegistry git-fn admin-fn)))

(m/=> parse-porcelain [:=> [:cat :any] [:vector RegisteredWorktree]])
