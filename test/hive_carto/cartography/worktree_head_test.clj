;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.worktree-head-test
  "`head-sha-of` reads the commit a tree has checked out from the on-disk
   shape git leaves, for a main checkout and a linked worktree, through loose
   refs and packed-refs, and answers nil outside any git tree."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.worktree :as wt]))

(def ^:private sha-a (apply str (repeat 40 "a")))
(def ^:private sha-b (apply str (repeat 40 "b")))
(def ^:private sha-c (apply str (repeat 40 "c")))

(defn- tmp-dir ^java.io.File []
  (.toFile (java.nio.file.Files/createTempDirectory
            "carto-head" (make-array java.nio.file.attribute.FileAttribute 0))))

(defn- spit-in [^java.io.File root rel text]
  (let [f (io/file root rel)]
    (io/make-parents f)
    (spit f text)
    f))

(defn- delete-tree [^java.io.File f]
  (doseq [x (reverse (file-seq f))] (.delete ^java.io.File x)))

(defmacro ^:private with-tree [[sym] & body]
  `(let [~sym (tmp-dir)]
     (try ~@body (finally (delete-tree ~sym)))))

(deftest a-main-checkout-answers-its-loose-branch-ref
  (with-tree [root]
    (spit-in root ".git/HEAD" "ref: refs/heads/main\n")
    (spit-in root ".git/refs/heads/main" (str sha-a "\n"))
    (.mkdirs (io/file root "src" "deep"))
    (is (= sha-a (wt/head-sha-of (.getPath root))))
    (testing "a path below the root walks up to it"
      (is (= sha-a (wt/head-sha-of (.getPath (io/file root "src" "deep"))))))))

(deftest a-packed-branch-is-read-from-packed-refs
  (with-tree [root]
    (spit-in root ".git/HEAD" "ref: refs/heads/staging\n")
    (spit-in root ".git/packed-refs"
             (str "# pack-refs with: peeled fully-peeled sorted\n"
                  sha-b " refs/heads/main\n"
                  sha-c " refs/heads/staging\n"))
    (is (= sha-c (wt/head-sha-of (.getPath root))))))

(deftest a-detached-head-is-its-own-sha
  (with-tree [root]
    (spit-in root ".git/HEAD" (str sha-b "\n"))
    (is (= sha-b (wt/head-sha-of (.getPath root))))))

(deftest a-linked-worktree-answers-its-own-head-not-the-mains
  (with-tree [base]
    (let [main (io/file base "main")
          wtd  (io/file base "wt")
          adm  (io/file main ".git" "worktrees" "wt")]
      (spit-in main ".git/HEAD" "ref: refs/heads/main\n")
      (spit-in main ".git/refs/heads/main" sha-a)
      (spit-in main ".git/refs/heads/feat" sha-b)
      (spit-in adm "HEAD" "ref: refs/heads/feat\n")
      (spit-in adm "commondir" "../..\n")
      (spit-in wtd ".git" (str "gitdir: " (.getPath adm) "\n"))
      (is (= sha-a (wt/head-sha-of (.getPath main))))
      (is (= sha-b (wt/head-sha-of (.getPath wtd)))))))

(deftest no-tree-or-an-unborn-branch-answers-nil
  (with-tree [root]
    (spit-in root "x.txt" "")
    (testing "an unborn branch has no sha yet"
      (spit-in root ".git/HEAD" "ref: refs/heads/main\n")
      (is (nil? (wt/head-sha-of (.getPath root))))))
  (is (nil? (wt/head-sha-of nil)))
  (is (nil? (wt/head-sha-of ""))))
