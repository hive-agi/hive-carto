;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.read.verify-iso-source-roots-test
  "Regression net for verify-isomorphism's namespace -> file probe.

   `missing-requires` reads a caller's `:require` clauses through
   `read-file-requires` -> `file-of-ns`. While that probe hardcoded the root
   list [\"src\" \"test\"], every namespace living under a declared source root
   outside deps.edn `:paths` answered nil, so its requires were unreadable and
   no missing-require fault could ever be proved for it.

   Fixture is this repo: `.hive-project.edn` declares :carto :source-roots
   [\"dev\" \"dev-typed\" \"proofs\" \"resources\" \"src\" \"test\" \"test-recife\"]
   while deps.edn :paths is only [\"src\" \"resources\"], so proofs/ is a live
   source root the old literal could never reach."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.artisan.carto.read.verify-iso :as verify-iso]
            [hive-shape.fs.source-exts :as ext]))

;; Private-var reach: the probe is an implementation detail of the iso check,
;; and the defect is only observable at this seam.
(def ^:private source-root-candidates #'verify-iso/source-root-candidates)
(def ^:private file-of-ns             #'verify-iso/file-of-ns)
(def ^:private read-file-requires     #'verify-iso/read-file-requires)

(def ^:private repo-dir   (System/getProperty "user.dir"))
(def ^:private proofs-ns  "hive-carto.proofs.locate-algebra")
(def ^:private proofs-rel "proofs/hive_carto/proofs/locate_algebra.clj")
(def ^:private self-ns    "hive-carto.artisan.carto.read.verify-iso")
(def ^:private self-rel   "src/hive_carto/artisan/carto/read/verify_iso.clj")

(defn- proofs-file ^java.io.File [] (io/file repo-dir proofs-rel))

(defn- canon [f] (.getCanonicalPath (io/file (str f))))

(defn- empty-project-dir
  "Path of a fresh directory holding no source roots at all."
  []
  (str (java.nio.file.Files/createTempDirectory
        "verify-iso-roots"
        (into-array java.nio.file.attribute.FileAttribute []))))

(deftest fixture-is-a-source-root-outside-deps-paths
  (testing "proofs/ holds the fixture ns and src//test/ do not"
    (is (.isFile (proofs-file))
        (str "fixture missing - run the suite from the repo root; looked for "
             (.getPath (proofs-file))))
    (is (not (.isFile (io/file repo-dir "src/hive_carto/proofs/locate_algebra.clj")))
        "the same ns must NOT also live under src/, or the test proves nothing")
    (is (not (.isFile (io/file repo-dir "test/hive_carto/proofs/locate_algebra.clj")))
        "...nor under test/")))

(deftest declared-source-roots-join-the-candidate-list
  (testing "candidates keep src/test first, then carry the declared roots"
    (let [roots (source-root-candidates repo-dir)]
      (is (= ["src" "test"] (vec (take 2 roots)))
          "src/test must stay first so the common case stats nothing extra")
      (is (contains? (set roots) "proofs")
          "declared :carto :source-roots absent - the hardcoded list is back")
      (is (contains? (set roots) "test-recife"))
      (is (= (count roots) (count (distinct roots)))
          "no root is probed twice"))))

(deftest ns-under-a-declared-source-root-resolves-to-its-file
  (testing "file-of-ns finds a ns whose only home is proofs/"
    (let [f (file-of-ns proofs-ns repo-dir)]
      (is (some? f)
          "was nil: file-of-ns is probing a hardcoded [src test] list again")
      (is (= (canon (proofs-file)) (canon f))
          "resolved to the proofs/ file, not a src/ or test/ lookalike"))))

(deftest requires-of-a-ns-under-a-declared-source-root-are-read
  (testing "read-file-requires parses the proofs/ file's own ns form"
    (let [reqs (read-file-requires proofs-ns repo-dir)]
      (is (set? reqs) "was nil: the file backing the ns was never located")
      (is (every? (set reqs) ["ansatz.core" "ansatz.kernel.env" "ansatz.kernel.name"])
          "every :require of the proofs/ ns form must be reported"))))

(deftest src-ns-still-resolves
  (testing "control - a src/ ns keeps resolving, with its requires"
    (is (= (canon (io/file repo-dir self-rel))
           (canon (file-of-ns self-ns repo-dir))))
    (is (every? (set (read-file-requires self-ns repo-dir))
                ["hive-carto.structural" "hive-shape.fs.ops"])
        "the probe funnels through hive-shape.fs.ops")))

(deftest project-without-source-roots-still-answers-nil
  (testing "a project dir with nothing on disk degrades to the registry's literal roots"
    (let [dir   (empty-project-dir)
          roots (vec (source-root-candidates dir))]
      (is (= (vec ext/literal-source-roots) roots)
          "the unfiltered fallback is load-bearing: standard roots stay probed")
      (is (= ["src" "test"] (subvec roots 0 2))
          "src and test stay first, ahead of whatever else the registry contributes")
      (is (nil? (file-of-ns proofs-ns dir)) "no file on disk -> honest nil")
      (is (nil? (read-file-requires proofs-ns dir))))))

(deftest unlocatable-ns-answers-nil
  (testing "blank / unknown namespaces answer nil, never a stub path"
    (is (nil? (file-of-ns nil repo-dir)))
    (is (nil? (file-of-ns "" repo-dir)))
    (is (nil? (file-of-ns "   " repo-dir)))
    (is (nil? (file-of-ns "no.such.namespace.anywhere" repo-dir)))))
