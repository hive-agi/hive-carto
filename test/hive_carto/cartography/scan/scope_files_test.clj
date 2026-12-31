;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.scope-files-test
  "scope-files: a file system check is made per directory, not per file, the
   answer matches the reference collector on odd inputs, and every stamp that
   decides a verdict is rechecked on the next call."
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-cache.core :as cache-core]
            [hive-carto.cartography.scan.discovery :as d]
            [hive-carto.cartography.scan.scope-files-reference :as ref])
  (:import [java.io File]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(defn- outcome
  "The function's value, or [:threw error] when the oracle could not answer."
  [f]
  (try (f)
       (catch clojure.lang.ExceptionInfo e
         [:threw (:error (ex-data e))])))

(defn- tmp-dir ^File []
  (.getCanonicalFile
   (.toFile (Files/createTempDirectory "carto-scope-files" (into-array FileAttribute [])))))

(defn- git! [^File dir & args]
  (let [{:keys [exit err]} (apply shell/sh "git" "-C" (str dir) args)]
    (assert (zero? exit) (str "git " args ": " err))))

(defn- spit! [^File dir rel s]
  (let [f (io/file dir rel)]
    (io/make-parents f)
    (spit f s)
    f))

(defn- repo ^File []
  (let [dir (tmp-dir)]
    (git! dir "init" "-q")
    (git! dir "config" "user.email" "t@t")
    (git! dir "config" "user.name" "t")
    (spit! dir ".gitignore" "*.log\nignored/\n")
    (spit! dir "src/a.clj" "(ns a)")
    (git! dir "add" ".")
    (git! dir "commit" "-q" "-m" "init")
    dir))

;; =============================================================================
;; File system checks scale with directories, not files
;; =============================================================================

(defn- probe-var [] (resolve 'hive-carto.cartography.scan.discovery/*fs-probe*))

(defn- checks [root paths]
  (let [n (atom 0)
        v (probe-var)]
    (if v
      (with-bindings {v (fn [_ _ thunk] (swap! n inc) (thunk))}
        (d/scope-files root paths))
      (d/scope-files root paths))
    @n))

(deftest files-in-one-directory-add-no-file-system-checks
  (let [dir  (repo)
        one  [(str dir "/src/a.clj")]
        many (into one (map #(str dir "/src/f" % ".clj") (range 49)))]
    (doseq [p (rest many)]
      (spit! dir (str "src/f" (last (str/split p #"/")) "") "(ns f)"))
    (testing "the probe seam counts real checks"
      (is (pos? (checks dir one))))
    (testing "50 files in one directory cost the same checks as 1"
      (is (= (checks dir one) (checks dir many))))))

;; =============================================================================
;; The answer is the reference answer, for odd inputs
;; =============================================================================

(defn- odd-root []
  (let [dir (repo)
        root (str dir)]
    (git! dir "config" "core.ignoreCase" "false")
    (spit! dir "nestdir/.git/HEAD" "ref: refs/heads/main\n")
    (spit! dir "nestdir/x.clj" "(ns nestdir.x)")
    (spit! dir "nestfile/.git" "gitdir: /missing\n")
    (spit! dir "nestfile/y.clj" "(ns nestfile.y)")
    (spit! dir "gone/z.clj" "(ns gone.z)")
    (spit! dir "real/r.clj" "(ns real.r)")
    (spit! dir "real/.gitignore" "*.skip\n")
    (Files/createSymbolicLink (.toPath (io/file dir "link"))
                              (.toPath (io/file dir "real"))
                              (into-array FileAttribute []))
    (spit! dir "nestdir/../src/b.clj" "(ns b)")
    (spit! dir "src/other.log" "log")
    root))

(defn- odd-pool [root]
  [(str root "/src/a.clj")
   (str root "/./src/a.clj")
   (str root "/src/../src/a.clj")
   (str root "/nestdir/../src/a.clj")
   (str root "/src/a.clj")
   (str root "/src/missing.clj")
   (str root "/src/other.log")
   (str root "/ignored/deep/f.clj")
   (str root "/nestdir/x.clj")
   (str root "/nestdir")
   (str root "/nestfile/y.clj")
   (str root "/gone/z.clj")
   (str root "/real/r.clj")
   (str root "/real/r.skip")
   (str root "/link/r.clj")
   (str root "/link/r.skip")
   (str root "/link/../src/a.clj")
   root
   (str root "/")
   (str root "/.")
   (str root "x/src/b.clj")
   "/tmp/elsewhere/z.clj"
   nil
   42
   :kw
   "src/a.clj"])

(deftest equals-the-reference-collector-on-odd-inputs
  (let [root (odd-root)
        pool (odd-pool root)]
    (testing "each input alone"
      (doseq [p pool]
        (is (= (outcome #(ref/scope-files root [p]))
               (outcome #(d/scope-files root [p])))
            (str "input " (pr-str p)))))
    (testing "the whole pool together, duplicates included"
      (is (= (outcome #(ref/scope-files root pool))
             (outcome #(d/scope-files root pool)))))
    (testing "missing parent directories and a removed nested worktree"
      (let [removed (io/file root "removed-wt")
            _ (spit! (io/file root "removed-wt") "q.clj" "(ns q)")
            _ (spit! (io/file root "removed-wt") ".git" "gitdir: /nowhere\n")
            paths [(str root "/removed-wt/q.clj")
                   (str root "/removed-wt/.git")]]
        (run! io/delete-file (reverse (file-seq removed)))
        (is (= (outcome #(ref/scope-files root paths))
               (outcome #(d/scope-files root paths))))))
    (testing "generated subsets of the pool"
      (let [rng (java.util.Random. 424242)]
        (dotimes [_ 60]
          (let [n (int (.nextInt rng 13))
                picked (repeatedly n #(nth pool (.nextInt rng (count pool))))]
            (is (= (outcome #(ref/scope-files root picked))
                   (outcome #(d/scope-files root picked)))
                (str "subset " (pr-str picked)))))))))

;; =============================================================================
;; Every stamp that decides a verdict is rechecked on the next call
;; =============================================================================

(deftest the-directories-above-a-path-do-not-include-the-path
  (is (= #{"a/" "a/b/"} (#'d/dir-prefixes ["a/b/c.clj" "a/d.clj" "e.clj"])))
  (is (= #{"a/"} (#'d/dir-prefixes ["a/b/" "a/b//"]))
      "a trailing slash adds no directory"))

(defn- counting-oracle [calls]
  (fn [root rels] (swap! calls inc) (ref/git-ignored root rels)))

(deftest every-deciding-stamp-invalidates-the-next-verdict
  (let [dir   (repo)
        cache (cache-core/bounded-cache {})
        calls (atom 0)
        opts  {:oracle-fn (counting-oracle calls) :cache cache}
        ask   (fn [rels] (:ok (d/cached-git-ignored (str dir) rels opts)))
        rels  ["src/deep/f.clj" "src/a.clj"]]
    (is (= #{} (ask rels)))
    (is (= 1 @calls) "cold: one oracle call")
    (is (= #{} (ask rels)))
    (is (= 1 @calls) "warm: no oracle call")
    (testing "a nested .gitignore created, changed, then deleted"
      (let [f (spit! dir "src/deep/.gitignore" "*.clj\n")]
        (is (= #{"src/deep/f.clj"} (ask rels)))
        (is (= 2 @calls))
        (spit f "*.clj\n!f.clj\n")
        (is (= #{} (ask rels)))
        (is (= 3 @calls))
        (.delete f)
        (is (= #{} (ask rels)))
        (is (= 4 @calls))))
    (testing "a .git/config edit"
      (spit! dir ".git/config" (slurp (io/file dir ".git/config")))
      (ask rels)
      (is (= 5 @calls)))
    (testing "a HEAD change"
      (git! dir "checkout" "-q" "-b" "other")
      (ask rels)
      (is (= 6 @calls)))
    (testing "an info/exclude edit"
      (spit! dir ".git/info/exclude" "*.clj\n")
      (is (= #{"src/deep/f.clj"} (ask rels)))
      (is (= 7 @calls)))))
