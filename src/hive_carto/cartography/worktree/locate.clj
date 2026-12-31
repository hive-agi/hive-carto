;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.worktree.locate
  "Branch -> the linked worktree that has it checked out. Filesystem only.

   A lookup reads the HEAD of each admin directory until one names the branch,
   then that one worktree. The admin directory that answered for the checkout
   asked about is remembered and judged first the next time, by the same three
   file reads. A miss is never remembered, and neither is a worktree of a
   nested checkout: whether that branch is ambiguous depends on every other
   nested checkout."
  (:require [clojure.string :as str]
            [hive-carto.cartography.worktree :as wt]
            [hive-dsl.result :as r]
            [malli.core :as m])
  (:import [java.io File]))

(def max-remembered
  "How many admin directories a cache holds before it starts over."
  512)

(defonce ^:private found-admins (atom {}))

(defn- worktree-on
  "The root of the worktree the admin directory `admin` registers, when that
   worktree is on `branch` and its `.git` points back at `admin`; else nil.
   One file read for another branch, three for this one."
  [^File admin branch]
  (when (= branch (wt/head-branch admin))
    (when-let [dir (wt/admin->worktree-dir admin)]
      (when (= (.getCanonicalFile admin) (wt/gitdir-of dir))
        dir))))

(defn- own-worktree
  "[admin directory, worktree root] of the checkout at `main-dir` on `branch`,
   or nil."
  [main-dir branch]
  (some (fn [admin]
          (when-let [dir (worktree-on admin branch)]
            [admin dir]))
        (wt/admin-dirs-of main-dir)))

(def nested-checkout-depth
  "How many directory levels below a root `nested-checkouts` descends."
  2)

(def ^:private unwalked-dirs
  "Directory names `nested-checkouts` never enters, besides dot-directories."
  #{"node_modules" "target"})

(defn nested-checkouts
  "The main git checkouts strictly below `root`, at most
   `nested-checkout-depth` levels down: directories whose `.git` is a
   DIRECTORY. Dot-directories and `unwalked-dirs` are not entered.
   [] when there are none."
  [root]
  (or (r/rescue nil
        (letfn [(walkable? [^File d]
                  (and (.isDirectory d)
                       (not (str/starts-with? (.getName d) "."))
                       (not (contains? unwalked-dirs (.getName d)))))
                (walk [^File d depth]
                  (when (pos? depth)
                    (mapcat (fn [^File c]
                              (cond->> (walk c (dec depth))
                                (.isDirectory (File. c ".git")) (cons (.getPath c))))
                            (filter walkable? (.listFiles d)))))]
          (when (string? root)
            (vec (walk (.getCanonicalFile (File. ^String root)) nested-checkout-depth)))))
      []))

(defn- nested-worktree
  "The one worktree on `branch` among the checkouts nested under `main-dir`, or
   nil when there is none or more than one."
  [main-dir branch]
  (let [hits (into [] (comp (keep #(second (own-worktree % branch))) (distinct))
                   (nested-checkouts main-dir))]
    (when (= 1 (count hits)) (first hits))))

(defn- remember
  [cache k admin]
  (assoc (if (< (count cache) max-remembered) cache {}) k admin))

(defn locate
  "`locate-worktree` over the given `cache`, an atom of
   {[main-dir branch] admin directory}."
  [cache main-dir branch]
  (let [k          [main-dir branch]
        remembered (get @cache k)]
    (or (when remembered (worktree-on remembered branch))
        (if-let [[admin dir] (own-worktree main-dir branch)]
          (do (swap! cache remember k admin)
              dir)
          (do (when remembered (swap! cache dissoc k))
              (nested-worktree main-dir branch))))))

(defn locate-worktree
  "The worktree checked out on `branch`, as its root path, or nil.

   Looked up first among the linked worktrees of the checkout at `main-dir`,
   then among those of the git checkouts nested under it
   (`nested-checkouts`): a project root is where its manifest lives, and a
   workspace manifest may sit above independent repositories. A branch
   checked out in worktrees of two nested checkouts is ambiguous and answers
   nil."
  [main-dir branch]
  (locate found-admins main-dir branch))

(m/=> recorded-worktree-dir [:=> [:cat :any :any] [:maybe :string]])

(defn recorded-worktree-dir
  "The directory git's admin records name for the worktree on `branch`, of the
   checkout at `main-dir` or of one nested under it, whether or not that
   directory still exists. nil when no record names the branch (it was pruned,
   or never was). Filesystem only."
  [main-dir branch]
  (r/rescue nil
    (letfn [(recorded [^File admin]
              (when (= branch (wt/head-branch admin))
                (wt/admin-recorded-worktree-dir admin)))]
      (some (fn [dir] (some recorded (wt/admin-dirs-of dir)))
            (cons main-dir (nested-checkouts main-dir))))))

(m/=> nested-checkouts [:=> [:cat :any] [:vector :string]])
(m/=> locate [:=> [:cat [:fn #(instance? clojure.lang.IDeref %)] :any :any] [:maybe :string]])
(m/=> locate-worktree [:=> [:cat :any :any] [:maybe :string]])
