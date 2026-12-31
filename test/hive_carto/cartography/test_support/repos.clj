;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.test-support.repos
  "Where the sibling repos are, for tests that legitimately need a REAL one on
   disk (scope canonicalisation walks .hive-project.edn; a churn detector reads
   a real git history). Derived from this repo's own location — never a literal
   /home/<user> path, which is a hardcoded collaborator and fails on any other
   host.

   Two distinct questions, kept apart on purpose:
     `sibling`      -> the path, or nil when that repo is not on this disk
     `when-sibling` -> run the body, or SKIP LOUDLY naming the test

   The skip must be loud because the alternative is worse than a failure: these
   tests compare a by-path reading against a by-project-id reading, and with no
   repo present BOTH sides are empty, so the assertion passes while having
   compared nothing."
  (:require [hive-carto.cartography.test-support.carto-isolation :as iso]
            [clojure.string :as str]))

(defn- read-pointer
  "Trimmed first line of file `f` with `prefix` stripped, or nil when `f` is
   not a file or its first line does not start with `prefix`."
  [^java.io.File f ^String prefix]
  (when (.isFile f)
    (let [line (-> (slurp f) str/split-lines first (or "") str/trim)]
      (when (and (seq line) (.startsWith line prefix))
        (str/trim (subs line (count prefix)))))))

(defn- resolve-against
  "File for path string `p`, taken relative to directory `base` unless absolute."
  ^java.io.File [^java.io.File base ^String p]
  (let [f (java.io.File. p)]
    (.getCanonicalFile (if (.isAbsolute f) f (java.io.File. base p)))))

(defn checkout-root
  "Canonical path of the MAIN checkout that working tree `dir` belongs to.

   A main checkout has a .git DIRECTORY and is its own answer. A linked
   worktree (git worktree add) has a .git FILE reading `gitdir: <path>`, and
   that gitdir holds a `commondir` file pointing at the shared .git directory,
   whose parent is the main checkout. This mirrors
   `git rev-parse --git-common-dir` from the files alone, so the answer never
   depends on what any directory is NAMED. A .git file without commondir (a
   submodule) and a tree with no .git at all answer `dir` itself."
  [dir]
  (let [d   (.getCanonicalFile (java.io.File. (str dir)))
        dot (java.io.File. d ".git")]
    (.getPath
     (or (when (.isFile dot)
           (when-let [gd (read-pointer dot "gitdir:")]
             (let [gitdir (resolve-against d gd)]
               (when-let [cd (read-pointer (java.io.File. gitdir "commondir") "")]
                 (.getParentFile (resolve-against gitdir cd))))))
         d))))

(def repo-root
  "Absolute path of this repo's main checkout, also when the suite runs from a
   linked worktree."
  (some-> (System/getProperty "user.dir") checkout-root))

(def workspace-root
  "Absolute path of the directory holding this repo and its siblings: the
   parent of the main checkout, never the parent of a linked worktree."
  (some-> repo-root java.io.File. .getParentFile .getPath))

(defn sibling-in
  "Absolute path of repo `repo-name` under directory `workspace`, or nil when
   either is missing or it is not a directory there."
  [workspace repo-name]
  (when (and workspace repo-name)
    (let [f (java.io.File. ^String workspace ^String repo-name)]
      (when (.isDirectory f) (.getPath f)))))

(defn sibling
  "Absolute path of sibling repo `repo-name`, or nil when it is not a directory
   on this disk."
  [repo-name]
  (sibling-in workspace-root repo-name))

(defn when-sibling
  "Call `(f path)` with sibling `repo-name`'s path, or SKIP naming test `t`.
   Returns nil when skipped."
  [t repo-name f]
  (if-let [p (sibling repo-name)]
    (f p)
    (iso/skip-note! t (str "sibling repo " repo-name
                           " is not on this disk (looked under " workspace-root ")"))))

(defn skip-if-vacuous
  "Guard for a comparison whose two sides can BOTH be empty. `counts` is the
   reading; when every value in it is nil or zero there is no scanned data, so
   the comparison would hold trivially. SKIP naming `t` instead, and return
   false; return true when the reading has substance."
  [t counts]
  (if (every? (fn [v] (or (nil? v) (zero? v))) (vals counts))
    (do (iso/skip-note! t (str "no scanned data for this scope " (pr-str counts)
                               " — the by-path vs by-pid comparison would be vacuous"))
        false)
    true))
