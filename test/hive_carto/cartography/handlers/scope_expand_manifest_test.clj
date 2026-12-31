;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.scope-expand-manifest-test
  "Pins what scope-expand reads from `.hive-project.edn` against real
   directory trees: a manifest present, absent, malformed or not a map, a
   container nested in another, and a git worktree under a workspace."
  (:refer-clojure :exclude [abs])
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-carto.cartography.handlers.scope-expand :as se]))

(def ^:dynamic *root* nil)

(defn- write! [rel content]
  (let [f (io/file *root* rel)]
    (io/make-parents f)
    (spit f content)
    (.getPath f)))

(defn- manifest! [rel m]
  (write! (str rel (when (seq rel) "/") ".hive-project.edn") (pr-str m)))

(defn- d [rel] (io/file *root* rel))

(defn- abs [rel] (.getAbsolutePath (io/file *root* rel)))

(defn- delete-tree! [^java.io.File f]
  (when (.isDirectory f)
    (doseq [c (.listFiles f)] (delete-tree! c)))
  (.delete f))

(use-fixtures :each
  (fn [t]
    (let [root (.toFile (java.nio.file.Files/createTempDirectory
                         "carto-scope-manifest" (make-array java.nio.file.attribute.FileAttribute 0)))]
      (try (binding [*root* (.getAbsolutePath root)
                     se/*project-tree-resolver* (constantly nil)]
             (t))
           (finally (delete-tree! root))))))

(deftest manifest-present
  (manifest! "p" {:project-id "p" :language :clojure})
  (is (= {:project-id "p" :language :clojure} (se/read-hive-project-edn (d "p"))))
  (is (true? (se/clojure-scope? (d "p"))))
  (is (false? (se/workspace-scope? (d "p"))))
  (manifest! "py" {:project-id "py" :language :python})
  (write! "py/deps.edn" "{}")
  (is (false? (se/clojure-scope? (d "py"))) "a declared language beats a build file")
  (manifest! "ws" {:project-id "ws" :type :workspace})
  (is (true? (se/workspace-scope? (d "ws"))))
  (manifest! "um" {:project-id "um" :project-type :umbrella})
  (is (true? (se/workspace-scope? (d "um")))))

(deftest manifest-absent
  (.mkdirs (d "bare"))
  (is (nil? (se/read-hive-project-edn (d "bare"))))
  (is (false? (se/workspace-scope? (d "bare"))))
  (is (false? (se/clojure-scope? (d "bare"))))
  (write! "bb/bb.edn" "{}")
  (is (true? (se/clojure-scope? (d "bb"))) "no manifest: a build file decides")
  (is (nil? (se/read-hive-project-edn (d "nowhere"))))
  (is (nil? (se/workspace-scope? nil)))
  (is (= [] (se/disk-descendant-entries (d "bare") 5))))

(deftest manifest-unreadable
  (testing "malformed EDN reads as absent"
    (write! "bad/.hive-project.edn" "{:project-id \"bad\"")
    (write! "bad/deps.edn" "{}")
    (is (nil? (se/read-hive-project-edn (d "bad"))))
    (is (false? (se/workspace-scope? (d "bad"))))
    (is (true? (se/clojure-scope? (d "bad")))))
  (testing "an empty manifest reads as absent"
    (write! "empty/.hive-project.edn" "")
    (is (nil? (se/read-hive-project-edn (d "empty"))))
    (is (false? (se/workspace-scope? (d "empty")))))
  (testing "a manifest that is not a map declares nothing"
    (write! "vec/.hive-project.edn" "[:type :workspace]")
    (write! "vec/project.clj" "(defproject x)")
    (is (false? (se/workspace-scope? (d "vec"))))
    (is (true? (se/clojure-scope? (d "vec"))))
    (manifest! "holder" {:project-id "holder" :type :workspace})
    (write! "holder/kid/.hive-project.edn" "[:project-id \"kid\"]")
    (is (= [] (se/disk-descendant-entries (d "holder") 5)))))

(deftest nested-containers
  (manifest! "top" {:project-id "top" :type :workspace})
  (manifest! "top/mid" {:project-id "mid" :project-type :umbrella})
  (manifest! "top/mid/leaf" {:project-id "leaf"})
  (manifest! "top/other" {:project-id "other"})
  (write! "top/mid/leaf/src/a.clj" "(ns a)")
  (testing "the highest container ancestor wins"
    (is (= (abs "top") (se/find-workspace-ancestor (abs "top/mid/leaf/src"))))
    (is (= (abs "top") (se/find-workspace-ancestor (abs "top/mid")))))
  (testing "no container up the chain"
    (manifest! "solo" {:project-id "solo"})
    (is (nil? (se/find-workspace-ancestor (abs "solo")))))
  (testing "a malformed manifest up the chain is skipped, not fatal"
    (write! "top/mid/leaf/src/.hive-project.edn" "{:type")
    (is (= (abs "top") (se/find-workspace-ancestor (abs "top/mid/leaf/src")))))
  (testing "disk descendants carry their declared ids"
    (is (= #{["mid" (abs "top/mid")] ["leaf" (abs "top/mid/leaf")] ["other" (abs "top/other")]}
           (into #{} (map (juxt :scope #(.getAbsolutePath ^java.io.File (:dir %))))
                 (se/disk-descendant-entries (d "top") 5)))))
  (testing "members exclude containers and the workspace's own id"
    (manifest! "top/copy" {:project-id "top"})
    (is (= #{"leaf" "other"} (set (se/workspace-members (abs "top")))))))

(deftest worktree-under-a-workspace
  (manifest! "ws" {:project-id "ws" :type :workspace})
  (manifest! "ws/repo" {:project-id "repo"})
  (manifest! "ws/.worktrees/repo/fix/branch" {:project-id "repo"})
  (write! "ws/.worktrees/repo/fix/branch/.git" "gitdir: ../../../../repo/.git/worktrees/branch")
  (write! "ws/.worktrees/repo/fix/branch/deps.edn" "{}")
  (is (= (abs "ws") (se/find-workspace-ancestor (abs "ws/.worktrees/repo/fix/branch"))))
  (is (= {:project-id "repo"} (se/read-hive-project-edn (d "ws/.worktrees/repo/fix/branch"))))
  (is (true? (se/clojure-scope? (d "ws/.worktrees/repo/fix/branch"))))
  (is (= [{:scope "repo" :dir (abs "ws/repo")}]
         (mapv #(update % :dir (fn [^java.io.File f] (.getAbsolutePath f)))
               (se/disk-descendant-entries (d "ws") 5)))
      "a hidden .worktrees directory is never descended"))
