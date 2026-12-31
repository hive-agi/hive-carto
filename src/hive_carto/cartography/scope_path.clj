;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scope-path
  "Absolute-path scope spelling: symlink canonicalization and directory
   containment. `real-path` is the only filesystem read."
  (:require [clojure.string :as str]
            [hive-dsl.result :as r]))

(defn real-path
  "Canonical spelling of path `p` (symlinks resolved, `.`/`..` folded), or `p`
   unchanged when it cannot be canonicalized. Filesystem read."
  [p]
  (or (r/rescue nil
        (let [c (.getCanonicalPath (java.io.File. ^String (str p)))]
          (when-not (str/blank? c) c)))
      p))

(defn canonical-path-scope
  "Absolute-path scope `sc` respelled by `real-path-fn` (path -> path or nil).
   Any other scope, or a nil/blank answer, returns `sc` unchanged. Pure."
  [sc real-path-fn]
  (if (and (string? sc) (str/starts-with? sc "/"))
    (let [c (real-path-fn sc)]
      (if (and (string? c) (not (str/blank? c))) c sc))
    sc))

(defn canonical-scope
  "`canonical-path-scope` over the filesystem (`real-path`)."
  [sc]
  (canonical-path-scope sc real-path))

(defn path-under?
  "True when absolute path `p` is directory `root` or lies beneath it,
   bounded by a path separator. Pure."
  [p root]
  (boolean
   (and (string? p) (string? root) (not (str/blank? root))
        (let [trim (fn [s] (if (and (str/ends-with? s "/") (> (count s) 1))
                             (subs s 0 (dec (count s)))
                             s))
              root (trim root)
              p    (trim p)]
          (or (= p root) (str/starts-with? p (str root "/")))))))

(defn- dirs-below
  "Directory segments of `file` below `root` (the file name dropped). A
   relative `file` is read as relative to `root`. An absolute `file` with no
   `root`, or outside it, has none: a copy cannot be told from its scope
   without knowing where the scope starts. Pure."
  [root file]
  (let [rel  (cond
               (not (str/starts-with? file "/")) file
               (and (string? root) (path-under? file root))
               (subs file (count (str/replace root #"/+$" "")))
               :else nil)
        segs (into [] (remove str/blank?) (str/split (or rel "") #"/"))]
    (if (seq segs) (pop segs) [])))

(defn worktree-copy?
  "True when `file` lies in a worktree copy below `root`: under a `.worktrees`
   directory, a `.claude/worktrees` directory, or any directory whose name ends
   in `-wt`. Only segments BELOW `root` count, so a scope that is itself a
   linked worktree keeps its own files. Pure."
  [root file]
  (let [dirs (dirs-below root (str file))]
    (boolean
     (some (fn [i]
             (let [s (nth dirs i)]
               (or (= ".worktrees" s)
                   (str/ends-with? s "-wt")
                   (and (= "worktrees" s) (pos? i) (= ".claude" (nth dirs (dec i)))))))
           (range (count dirs))))))

(defn test-path?
  "True when `file` is test code below `root`: a directory segment named
   `test`, `tests` or `test-<x>`, or a `_test.clj(s|c)` file name. Pure."
  [root file]
  (let [f (str file)]
    (boolean (or (re-find #"_test\.clj[cs]?$" f)
                 (some #(re-matches #"tests?(-.+)?" %) (dirs-below root f))))))

(defn exclude-copies
  "Drop the `rows` whose `:file` is a worktree copy below `root` (unless
   `:include-worktrees?`) or test code (when `:exclude-tests?`). `root-of`
   maps a row to its root (a string, or nil when unknown). Answers
   `{:rows kept :dropped {:worktree-copies n :tests n}}`, zero counts omitted,
   and `rows` itself when nothing is dropped. Pure."
  [root-of rows {:keys [include-worktrees? exclude-tests?]}]
  (let [why  (fn [row]
               (let [root (root-of row) f (:file row)]
                 (cond
                   (not (string? f))                                  nil
                   (and (not include-worktrees?) (worktree-copy? root f)) :worktree-copies
                   (and exclude-tests? (test-path? root f))           :tests)))
        step (fn [acc row]
               (if-let [k (why row)]
                 (update-in acc [:dropped k] (fnil inc 0))
                 (update acc :rows conj row)))
        {:keys [dropped] :as out} (reduce step {:rows [] :dropped {}} rows)]
    (if (empty? dropped) {:rows (vec rows) :dropped {}} out)))
