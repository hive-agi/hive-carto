;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.project-dir-of-test
  "Pins what `bridges/project-dir-of` answers against real directory trees:
   a manifest present, none at all, a project nested in another, a git
   worktree under a workspace, and a path reached through a symlink."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-carto.carto-editing.bridges :as b]))

(def ^:dynamic *root* nil)

(defn- write! [rel content]
  (let [f (io/file *root* rel)]
    (io/make-parents f)
    (spit f content)
    (.getPath f)))

(defn- dir! [rel]
  (let [f (io/file *root* rel)]
    (.mkdirs f)
    (.getPath f)))

(defn- canon [rel]
  (.getCanonicalPath (io/file *root* rel)))

(defn- delete-tree! [^java.io.File f]
  (when (and (.isDirectory f)
             (not (java.nio.file.Files/isSymbolicLink (.toPath f))))
    (doseq [c (.listFiles f)] (delete-tree! c)))
  (.delete f))

(use-fixtures :each
  (fn [t]
    (let [root (.toFile (java.nio.file.Files/createTempDirectory
                         "carto-project-dir" (make-array java.nio.file.attribute.FileAttribute 0)))]
      (try (binding [*root* (.getPath root)] (t))
           (finally (delete-tree! root))))))

(deftest manifest-present
  (testing "deps.edn marks the project"
    (write! "proj/deps.edn" "{}")
    (is (= (canon "proj") (b/project-dir-of (write! "proj/src/a/core.clj" "(ns a.core)")))))
  (testing ".hive-project.edn alone marks the project"
    (write! "hp/.hive-project.edn" "{:project-id \"hp\"}")
    (is (= (canon "hp") (b/project-dir-of (write! "hp/src/x.clj" "(ns x)")))))
  (testing "a file that does not exist still finds its project"
    (is (= (canon "proj") (b/project-dir-of (str (canon "proj") "/src/a/missing.clj"))))
    (is (= (canon "proj") (b/project-dir-of (str (canon "proj") "/nodir/deeper/missing.clj")))))
  (testing "the answer is a canonical path"
    (is (= (canon "proj")
           (b/project-dir-of (str *root* "/proj/src/../src/a/core.clj"))))))

(deftest manifest-absent
  (is (nil? (b/project-dir-of (write! "bare/src/y.clj" "(ns y)")))
      "no marker anywhere up the chain")
  (is (nil? (b/project-dir-of "/")))
  (is (nil? (b/project-dir-of nil)))
  (testing "a marker that is a directory is not a manifest"
    (dir! "fake/deps.edn")
    (is (nil? (b/project-dir-of (write! "fake/src/z.clj" "(ns z)"))))))

(deftest nested-project
  (write! "outer/deps.edn" "{}")
  (write! "outer/inner/.hive-project.edn" "{:project-id \"inner\"}")
  (testing "the nearest marker wins"
    (is (= (canon "outer/inner")
           (b/project-dir-of (write! "outer/inner/src/i.clj" "(ns i)"))))
    (is (= (canon "outer")
           (b/project-dir-of (write! "outer/src/o.clj" "(ns o)")))))
  (testing "a directory path starts at its parent, not at itself"
    (is (= (canon "outer") (b/project-dir-of (canon "outer/inner"))))))

(deftest worktree-path
  (write! "ws/.hive-project.edn" "{:project-id \"ws\" :type :workspace}")
  (write! "ws/repo/deps.edn" "{}")
  (write! "ws/.worktrees/repo/fix/branch/deps.edn" "{}")
  (write! "ws/.worktrees/repo/fix/branch/.git" "gitdir: ../../../../repo/.git/worktrees/branch")
  (testing "a worktree file belongs to the worktree, not the main checkout or the workspace"
    (is (= (canon "ws/.worktrees/repo/fix/branch")
           (b/project-dir-of (write! "ws/.worktrees/repo/fix/branch/src/w.clj" "(ns w)")))))
  (testing "a path reached through a symlink answers the canonical target"
    (java.nio.file.Files/createSymbolicLink
     (.toPath (io/file *root* "link"))
     (.toPath (io/file *root* "ws/.worktrees/repo/fix/branch"))
     (make-array java.nio.file.attribute.FileAttribute 0))
    (write! "ws/.worktrees/repo/fix/branch/src/s.clj" "(ns s)")
    (is (= (canon "ws/.worktrees/repo/fix/branch")
           (b/project-dir-of (str *root* "/link/src/s.clj")))))
  (testing "a symlinked file answers the project of its target, not of the link"
    (write! "other/deps.edn" "{}")
    (dir! "other/src")
    (java.nio.file.Files/createSymbolicLink
     (.toPath (io/file *root* "other/src/l.clj"))
     (.toPath (io/file *root* "ws/.worktrees/repo/fix/branch/src/s.clj"))
     (make-array java.nio.file.attribute.FileAttribute 0))
    (is (= (canon "ws/.worktrees/repo/fix/branch")
           (b/project-dir-of (str *root* "/other/src/l.clj"))))))
