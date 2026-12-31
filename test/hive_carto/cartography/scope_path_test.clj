;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.scope-path-test
  "An absolute-path scope spelled through a symlink resolves to the same
   project, root and identity key as its canonical spelling."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.config :as config]
            [hive-carto.cartography.scope-path :as sp]))

(def ^:private links
  {"/h/u/.local/x" "/h/u/dotfiles/.local/x"})

(defn- stub-real [p] (get links p p))

(deftest canonical-path-scope-respells-an-absolute-path
  (testing "desired: the symlinked spelling becomes the canonical one"
    (is (= "/h/u/dotfiles/.local/x"
           (sp/canonical-path-scope "/h/u/.local/x" stub-real))))
  (testing "desired: an already-canonical path is unchanged"
    (is (= "/h/u/dotfiles/.local/x"
           (sp/canonical-path-scope "/h/u/dotfiles/.local/x" stub-real)))))

(deftest canonical-path-scope-leaves-non-paths-alone
  (let [boom (fn [_] (throw (ex-info "resolver must not run" {})))]
    (testing "undesired: a project-id, worktree id, nil or blank reaching the resolver"
      (is (= "hive-mcp" (sp/canonical-path-scope "hive-mcp" boom)))
      (is (= "hive-mcp@feat" (sp/canonical-path-scope "hive-mcp@feat" boom)))
      (is (nil? (sp/canonical-path-scope nil boom)))
      (is (= "" (sp/canonical-path-scope "" boom))))))

(deftest canonical-path-scope-falls-back-to-the-given-path
  (testing "undesired: a nil or blank resolver answer erasing the scope"
    (is (= "/a/b" (sp/canonical-path-scope "/a/b" (constantly nil))))
    (is (= "/a/b" (sp/canonical-path-scope "/a/b" (constantly " "))))))

(deftest path-under-is-bounded-by-a-directory
  (is (sp/path-under? "/r/proj" "/r/proj"))
  (is (sp/path-under? "/r/proj/src" "/r/proj/"))
  (is (sp/path-under? "/r/proj/" "/r/proj"))
  (is (not (sp/path-under? "/r/proj-2" "/r/proj")) "a string prefix is not containment")
  (is (not (sp/path-under? "/h/u/.local/x" "/h/u/dotfiles/.local/x")))
  (is (not (sp/path-under? nil "/r")))
  (is (not (sp/path-under? "/r" nil))))

(deftest worktree-copies-are-told-from-their-scope
  (testing "desired: the three copy spellings below the root"
    (is (sp/worktree-copy? "/r" "/r/.worktrees/feat/src/a.clj"))
    (is (sp/worktree-copy? "/r" "/r/.claude/worktrees/x/src/a.clj"))
    (is (sp/worktree-copy? "/r/" "/r/hive-agent-wt/src/a.clj"))
    (is (sp/worktree-copy? "/r" ".worktrees/feat/a.clj") "a relative file is read against the root"))
  (testing "undesired: the scope's own files, or a scope that IS a worktree"
    (is (not (sp/worktree-copy? "/r" "/r/src/a.clj")))
    (is (not (sp/worktree-copy? "/r/.worktrees/feat" "/r/.worktrees/feat/src/a.clj")))
    (is (not (sp/worktree-copy? "/w/repo-wt" "/w/repo-wt/src/a.clj")))
    (is (not (sp/worktree-copy? "/r" "/r/src/worktrees/a.clj")) "worktrees alone is not .claude/worktrees")
    (is (not (sp/worktree-copy? "/r" "/r/src/hive-wt.clj")) "a FILE ending -wt is not a directory")
    (is (not (sp/worktree-copy? nil "/r/.worktrees/x/a.clj")) "no root: nothing can be proven a copy")))

(deftest test-code-is-told-by-directory-or-file-name
  (is (sp/test-path? "/r" "/r/test/a.clj"))
  (is (sp/test-path? "/r" "/r/test-cljs/a.cljs"))
  (is (sp/test-path? "/r" "/r/src/a_test.clj"))
  (is (not (sp/test-path? "/test" "/test/src/a.clj")) "the root's own name does not count")
  (is (not (sp/test-path? "/r" "/r/src/testing.clj"))))

(deftest exclude-copies-counts-what-it-drops
  (let [own   {:qn "a/b" :file "/r/src/a.clj"}
        copy  {:qn "a/b" :file "/r/.worktrees/x/src/a.clj"}
        wt    {:qn "a/b" :file "/r/hive-agent-wt/src/a.clj"}
        tst   {:qn "a/t" :file "/r/test/a_test.clj"}
        rows  [own copy wt tst]
        root  (constantly "/r")]
    (testing "desired: worktree copies go by default, tests stay"
      (is (= {:rows [own tst] :dropped {:worktree-copies 2}}
             (sp/exclude-copies root rows {}))))
    (testing "desired: exclude-tests drops tests too"
      (is (= {:rows [own] :dropped {:worktree-copies 2 :tests 1}}
             (sp/exclude-copies root rows {:exclude-tests? true}))))
    (testing "desired: include-worktrees keeps every row"
      (is (= {:rows rows :dropped {}}
             (sp/exclude-copies root rows {:include-worktrees? true}))))
    (testing "undesired: dropping a row with no file, which nothing proves a copy"
      (is (= [{:qn "x/y"}] (:rows (sp/exclude-copies root [{:qn "x/y"}] {})))))))

(defn- tmp-dir ^java.io.File [prefix]
  (.toFile (java.nio.file.Files/createTempDirectory
            prefix (make-array java.nio.file.attribute.FileAttribute 0))))

(defn- symlink! [^java.io.File link ^java.io.File target]
  (java.nio.file.Files/createSymbolicLink
   (.toPath link) (.toPath target) (make-array java.nio.file.attribute.FileAttribute 0)))

(deftest both-spellings-resolve-to-one-project
  (let [real  (tmp-dir "carto-real")
        proj  (doto (java.io.File. real "proj") .mkdirs)
        _     (spit (java.io.File. proj ".hive-project.edn") "{:project-id \"symlink-probe\"}")
        hold  (tmp-dir "carto-link")
        link  (java.io.File. hold "dot")
        _     (symlink! link real)
        canon (.getCanonicalPath proj)
        via   (str (.getPath link) "/proj")]
    (testing "desired: real-path follows the symlink"
      (is (= canon (sp/real-path via))))
    (testing "desired: the resolver hands every caller the canonical spelling"
      (is (= canon (config/resolve-scope-or-pwd via)))
      (is (= (config/resolve-scope-or-pwd canon) (config/resolve-scope-or-pwd via))))
    (testing "desired: one identity key for both spellings"
      (is (= "symlink-probe" (config/canonical-project-id via)))
      (is (= (config/canonical-project-id canon) (config/canonical-project-id via))))
    (testing "desired: a manifest-less path keys under its canonical spelling"
      (let [bare (doto (java.io.File. real "bare") .mkdirs)]
        (is (= (.getCanonicalPath bare)
               (config/canonical-project-id (str (.getPath link) "/bare"))))))
    (testing "undesired: a missing path throwing instead of passing through"
      (is (string? (sp/real-path "/no/such/dir/anywhere"))))))
