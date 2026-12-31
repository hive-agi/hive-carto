;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.universe-cache-test
  "The per-root ignore-verdict cache in front of git's ignore oracle
: a warm read spawns no git, an ignored
   file stays masked, an edit of any `.gitignore` the verdict depends on or a
   worktree add invalidates, a worktree and its main checkout keep separate
   verdicts, and an oracle error is never cached. Real git repositories in a
   temp dir; the oracle is wrapped by injection (no with-redefs)."
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.test :refer [deftest is testing]]
            [hive-cache.core :as cache-core]
            [hive-carto.cartography.scan.discovery :as d]
            [hive-dsl.result :as r]))

(defn- tmp-dir []
  (.toFile (java.nio.file.Files/createTempDirectory
            "carto-universe-cache" (make-array java.nio.file.attribute.FileAttribute 0))))

(defn- git! [dir & args]
  (let [{:keys [exit err]} (apply shell/sh "git" "-C" (str dir) args)]
    (assert (zero? exit) (str "git " args ": " err))))

(defn- spit! [^java.io.File dir rel s]
  (let [f (io/file dir rel)]
    (io/make-parents f)
    (spit f s)
    f))

(defn- repo []
  (let [dir (.getCanonicalFile (tmp-dir))]
    (git! dir "init" "-q")
    (git! dir "config" "user.email" "t@t")
    (git! dir "config" "user.name" "t")
    (spit! dir ".gitignore" "*.log\n")
    (spit! dir "src/a.clj" "(ns a)")
    (git! dir "add" ".")
    (git! dir "commit" "-q" "-m" "init")
    dir))

(defn- counting-oracle
  "The real oracle, counting the calls it answers."
  [calls]
  (fn [root rels] (swap! calls inc) (d/git-ignored root rels)))

(defn- verdicts [root rels opts]
  (:ok (d/cached-git-ignored (str root) rels opts)))

(deftest warm-read-asks-no-oracle-and-ignored-stays-masked
  (let [dir   (repo)
        calls (atom 0)
        opts  {:oracle-fn (counting-oracle calls) :cache (cache-core/bounded-cache {})}
        rels  ["src/a.clj" "src/b.log" "out.log"]]
    (is (= #{"src/b.log" "out.log"} (verdicts dir rels opts)))
    (is (= 1 @calls) "cold: ONE batched oracle call for every path")
    (dotimes [_ 5]
      (is (= #{"src/b.log" "out.log"} (verdicts dir rels opts)) "ignored files stay masked"))
    (is (= 1 @calls) "warm: no oracle call")
    (testing "only the uncached path reaches the oracle"
      (is (= #{"c.log"} (verdicts dir ["src/a.clj" "c.log"] opts)))
      (is (= 2 @calls)))))

(deftest gitignore-edit-invalidates
  (let [dir   (repo)
        calls (atom 0)
        opts  {:oracle-fn (counting-oracle calls) :cache (cache-core/bounded-cache {})}]
    (is (= #{"x.log"} (verdicts dir ["x.log" "x.tmp"] opts)))
    (testing "root .gitignore edit"
      (spit! dir ".gitignore" "*.tmp\n")
      (is (= #{"x.tmp"} (verdicts dir ["x.log" "x.tmp"] opts)))
      (is (= 2 @calls)))
    (testing "a nested .gitignore created after the verdict was cached"
      (is (= #{} (verdicts dir ["src/a.clj" "src/z.edn"] opts)))
      (spit! dir "src/.gitignore" "*.edn\n")
      (is (= #{"src/z.edn"} (verdicts dir ["src/a.clj" "src/z.edn"] opts))))
    (testing "info/exclude edit"
      (spit! dir ".git/info/exclude" "*.clj\n")
      (is (contains? (verdicts dir ["notes.clj"] opts) "notes.clj")))))

(deftest worktree-and-main-checkout-keep-separate-verdicts
  (let [main  (repo)
        wtdir (io/file (.getParentFile main) (str (.getName main) "-wt"))
        calls (atom 0)
        cache (cache-core/bounded-cache {})
        opts  {:oracle-fn (counting-oracle calls) :cache cache}]
    (is (= #{} (verdicts main ["w.cache"] opts)))
    (git! main "worktree" "add" "-q" (str wtdir))
    (spit! wtdir ".gitignore" "*.log\n*.cache\n")
    (testing "the worktree's own .gitignore decides its verdicts"
      (is (= #{"w.cache"} (verdicts wtdir ["w.cache"] opts))))
    (testing "main's cached verdict is unaffected by the worktree's ignore file"
      (is (= #{} (verdicts main ["w.cache"] opts))))
    (testing "the worktree add (git dir worktrees/) invalidated main's entry"
      (is (= 3 @calls)))
    (testing "a path inside the nested worktree is still masked from main by scope-files"
      (let [owned (d/scope-files (str main) [(str main "/src/a.clj")
                                             (str wtdir "/src/a.clj")
                                             (str main "/x.log")])]
        (is (= #{(str main "/src/a.clj")} owned))))))

(deftest oracle-error-is-never-cached
  (let [dir   (repo)
        calls (atom 0)
        fail? (atom true)
        cache (cache-core/bounded-cache {})
        opts  {:cache cache
               :oracle-fn (fn [root rels]
                            (swap! calls inc)
                            (if @fail?
                              (r/err :universe/oracle-unavailable {:root root})
                              (d/git-ignored root rels)))}]
    (is (r/err? (d/cached-git-ignored (str dir) ["a.log"] opts)))
    (is (r/err? (d/cached-git-ignored (str dir) ["a.log"] opts)) "still undecided, not 'nothing ignored'")
    (reset! fail? false)
    (is (= #{"a.log"} (verdicts dir ["a.log"] opts)))
    (is (= 3 @calls))))

(deftest root-outside-git-bypasses-cache
  (let [dir   (.getCanonicalFile (tmp-dir))
        calls (atom 0)
        opts  {:cache (cache-core/bounded-cache {})
               :oracle-fn (fn [_ _] (swap! calls inc) (r/err :universe/oracle-unavailable {}))}]
    (is (r/err? (d/cached-git-ignored (str dir) ["a"] opts)))
    (is (r/err? (d/cached-git-ignored (str dir) ["a"] opts)))
    (is (= 2 @calls))))
