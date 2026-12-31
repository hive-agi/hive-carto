;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.relocate.plugin.fs-git-clean-test
  "Real-git acceptance for FsRepo's `-git-clean?` — the target-clean gate the
   relocate plan/apply consults. Pins both sides of the decision: a committed,
   clean sub-package that is NOT its own git toplevel IS clean (status scoped to
   the subtree), while a fresh dir inside a clean parent repo is NOT."
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as sh]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.relocate.plugin.fs :as fs]
            [hive-carto.relocate.port :as port]))

(defn- git!
  "Run git in `dir` with a self-contained identity (no global config needed)."
  [dir & args]
  (apply sh/sh "git" "-C" (str dir)
         "-c" "user.name=carto-test"
         "-c" "user.email=carto-test@example.invalid"
         "-c" "commit.gpgsign=false"
         args))

(defn- write! [root rel content]
  (let [f (io/file root rel)]
    (io/make-parents f)
    (spit f content)
    f))

(defn- temp-root! []
  (str (java.nio.file.Files/createTempDirectory
        "carto-git-clean"
        (into-array java.nio.file.attribute.FileAttribute []))))

(defn- rm-rf! [root]
  (doseq [^java.io.File f (reverse (file-seq (io/file root)))]
    (.delete f)))

(defn- clean? [dir]
  (port/-git-clean? (fs/->fs) {:repo/root (str dir)}))

(deftest committed-clean-non-toplevel-subdir-is-clean
  (let [root (temp-root!)]
    (try
      (git! root "init" "-q")
      (write! root "libs/pkg/src/pkg/core.clj" "(ns pkg.core)")
      (write! root "README.md" "top")
      (git! root "add" "-A")
      (git! root "commit" "-q" "-m" "init")
      (testing "the git toplevel itself is clean"
        (is (true? (clean? root))))
      (testing "a committed, clean sub-package that is NOT its own toplevel is clean"
        (is (true? (clean? (io/file root "libs" "pkg")))))
      (testing "an uncommitted edit INSIDE the sub-package makes it dirty"
        (write! root "libs/pkg/src/pkg/core.clj" "(ns pkg.core) ;; edited")
        (is (false? (clean? (io/file root "libs" "pkg"))))
        (is (false? (clean? root))))
      (testing "dirt OUTSIDE the sub-package leaves the sub-package clean"
        (git! root "checkout" "--" "libs/pkg/src/pkg/core.clj")
        (write! root "README.md" "dirty top")
        (is (false? (clean? root)))
        (is (true? (clean? (io/file root "libs" "pkg")))))
      (finally (rm-rf! root)))))

(deftest a-fresh-dir-inside-a-clean-parent-repo-is-not-clean
  (let [root (temp-root!)]
    (try
      (git! root "init" "-q")
      (write! root "README.md" "top")
      (write! root ".gitignore" "ignored/\n")
      (git! root "add" "-A")
      (git! root "commit" "-q" "-m" "init")
      (is (true? (clean? root)) "the parent repo starts clean")
      (testing "an untracked dir carrying content"
        (write! root "fresh/src/x.clj" "(ns x)")
        (is (false? (clean? (io/file root "fresh")))))
      (testing "an empty dir git cannot even see"
        (.mkdirs (io/file root "empty"))
        (is (false? (clean? (io/file root "empty")))))
      (testing "a git-ignored dir, invisible to status"
        (write! root "ignored/y.clj" "(ns y)")
        (is (false? (clean? (io/file root "ignored")))))
      (finally (rm-rf! root)))))

(deftest a-dir-outside-any-git-repo-is-not-clean
  (let [root (temp-root!)]
    (try
      (write! root "src/x.clj" "(ns x)")
      (is (false? (clean? root)))
      (finally (rm-rf! root)))))
