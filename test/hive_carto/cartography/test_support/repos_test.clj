;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.test-support.repos-test
  "The portability guard is itself a gate, so it gets its own gate.

   `repos` exists to stop two failure modes that both LOOK green: a hardcoded
   /home/<user> path that fails only on someone else's machine, and a by-path
   vs by-project-id comparison where both sides are empty. A guard nobody
   tested would just relocate the problem."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-carto.cartography.test-support.carto-isolation :as iso]
            [hive-carto.cartography.test-support.repos :as repos]
            [clojure.java.shell :as sh]
            [clojure.string :as str]))

;; Exercising the guard necessarily fires `skip-note!`, whose printed line is
;; the signal CI counts to detect a suite that quietly stopped running. A
;; self-test must not inflate that count, so every skip raised here is named
;; SELFTEST and the shared `skipped` atom is restored afterwards.
(def ^:private t "SELFTEST(not-a-real-skip)")

(use-fixtures :once
  (fn [f]
    (let [before @iso/skipped]
      (try (f)
           (finally (reset! iso/skipped before))))))

(def ^:private this-repo
  "Directory name of this repo's main checkout, read from disk rather than
   spelled as a literal, so a checkout cloned under any name still finds itself."
  (some-> repos/repo-root java.io.File. .getName))

(deftest workspace-root-is-derived-not-literal
  (testing "it resolves to a real directory"
    (is (some? repos/workspace-root))
    (is (.isDirectory (java.io.File. ^String repos/workspace-root))))
  (testing "this repo is a CHILD of it: the root is the workspace, not the repo"
    (is (= repos/workspace-root (.getPath (.getParentFile (java.io.File. ^String repos/repo-root))))))
  (testing "the repo root is the main checkout of the tree the suite runs in"
    (let [here (.getCanonicalPath (java.io.File. (System/getProperty "user.dir")))]
      (is (= repos/repo-root (repos/checkout-root here))))))

(deftest sibling-answers-nil-rather-than-guessing
  (testing "an absent repo is nil, not a fabricated path"
    (is (nil? (repos/sibling "definitely-not-a-repo-here-9f3a2b"))))
  (testing "a present sibling resolves under the workspace root"
    ;; This repo's own main checkout is a sibling of itself under the
    ;; workspace; if this is ever nil the derivation broke, which is exactly
    ;; what this test exists to catch.
    (let [p (repos/sibling this-repo)]
      (is (some? p) "this repo must be visible as a sibling under its own workspace")
      (is (.isDirectory (java.io.File. ^String p)))
      (is (= repos/repo-root p)))))

(deftest when-sibling-runs-or-skips-and-never-fabricates
  (testing "present -> the body runs, and receives the path"
    (let [seen (atom nil)]
      (repos/when-sibling t this-repo (fn [p] (reset! seen p)))
      (is (some? @seen))
      (is (.isDirectory (java.io.File. ^String @seen)))))
  (testing "absent -> the body does NOT run, and the call yields nil"
    (let [ran (atom false)]
      (is (nil? (repos/when-sibling t"definitely-not-a-repo-here-9f3a2b"
                                    (fn [_] (reset! ran true)))))
      (is (false? @ran) "the body must not run against a path that is not there"))))

(defn- tmp-dir!
  "Fresh canonical temp directory."
  ^java.io.File []
  (.getCanonicalFile
   (.toFile (java.nio.file.Files/createTempDirectory
             "repos-test" (make-array java.nio.file.attribute.FileAttribute 0)))))

(defn- rm-rf! [^java.io.File f]
  (when (.isDirectory f) (run! rm-rf! (.listFiles f)))
  (.delete f))

(deftest checkout-root-pins-both-layouts
  ;; Both layouts built on disk, with names that deliberately do NOT match the
  ;; repo name, so passing proves the answer never depends on a directory name.
  (let [ws   (tmp-dir!)
        main (java.io.File. ws "some-clone-name")
        wt   (java.io.File. main ".claude/worktrees/unrelated-name")
        gd   (java.io.File. main ".git/worktrees/unrelated-name")]
    (try
      (.mkdirs (java.io.File. main ".git"))
      (.mkdirs wt)
      (.mkdirs gd)
      (spit (java.io.File. wt ".git") (str "gitdir: " (.getPath gd) "\n"))
      (spit (java.io.File. gd "commondir") "../..\n")
      (testing "main checkout layout: a .git DIRECTORY is its own root"
        (is (= (.getPath main) (repos/checkout-root (.getPath main)))))
      (testing "linked worktree layout: .git FILE -> gitdir -> commondir -> main"
        (is (= (.getPath main) (repos/checkout-root (.getPath wt)))))
      (testing "a relative gitdir pointer resolves against the worktree"
        (spit (java.io.File. wt ".git") "gitdir: ../../../.git/worktrees/unrelated-name\n")
        (is (= (.getPath main) (repos/checkout-root (.getPath wt)))))
      (testing "the sibling lookup then finds the main checkout under the workspace"
        (let [root (repos/checkout-root (.getPath wt))
              ws'  (.getPath (.getParentFile (java.io.File. ^String root)))]
          (is (= (.getPath ws) ws'))
          (is (= (.getPath main) (repos/sibling-in ws' "some-clone-name")))
          (is (nil? (repos/sibling-in ws' "unrelated-name"))
              "the worktree name is never fabricated into a sibling")))
      (testing "no .git, and a .git file without commondir (submodule), answer dir itself"
        (let [plain (java.io.File. ws "plain")
              sub   (java.io.File. ws "submodule")
              sgd   (java.io.File. ws "modgit")]
          (.mkdirs plain) (.mkdirs sub) (.mkdirs sgd)
          (spit (java.io.File. sub ".git") (str "gitdir: " (.getPath sgd) "\n"))
          (is (= (.getPath plain) (repos/checkout-root (.getPath plain))))
          (is (= (.getPath sub) (repos/checkout-root (.getPath sub))))))
      (finally (rm-rf! ws)))))

(deftest checkout-root-agrees-with-git
  ;; Whatever layout the suite runs in, the file-only reading must match what
  ;; git itself reports as the common dir's parent.
  (let [here (System/getProperty "user.dir")
        {:keys [exit out]} (sh/sh "git" "rev-parse" "--path-format=absolute"
                                  "--git-common-dir" :dir here)]
    (if (zero? exit)
      (is (= (.getCanonicalPath (.getParentFile (java.io.File. ^String (str/trim out))))
             (repos/checkout-root here)))
      (iso/skip-note! t "git rev-parse unavailable"))))

(deftest skip-if-vacuous-discriminates-empty-from-substantive
  ;; The whole point: 0 = 0 is a passing assertion about nothing. This
  ;; predicate is what turns that into a visible skip, so it must be false
  ;; EXACTLY when the reading is empty.
  (testing "all-zero / all-nil / empty readings are vacuous"
    (is (false? (repos/skip-if-vacuous t{:callers 0 :def-cc nil :search 0})))
    (is (false? (repos/skip-if-vacuous t{})))
    (is (false? (repos/skip-if-vacuous t{:a nil :b nil}))))
  (testing "a single non-zero value is enough to make the comparison real"
    (is (true? (repos/skip-if-vacuous t{:callers 0 :def-cc nil :search 3})))
    (is (true? (repos/skip-if-vacuous t{:qn->caller-cnt 1}))))
  (testing "a negative count still counts as substance — the guard tests for
            EMPTY, not for well-formedness, and must not silently swallow one"
    (is (true? (repos/skip-if-vacuous t{:callers -1})))))
