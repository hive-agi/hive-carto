(ns hive-carto.cartography.scope-project-dir-test
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.config :as config]
            [hive-carto.cartography.scope :as scope]))

(defn- temp-dir []
  (doto (.toFile
         (java.nio.file.Files/createTempDirectory
          "carto-scope-root-"
          (make-array java.nio.file.attribute.FileAttribute 0)))
    (.deleteOnExit)))

(defn- project! [^java.io.File parent name pid]
  (let [dir (doto (java.io.File. parent name) (.mkdirs) (.deleteOnExit))
        manifest (doto (java.io.File. dir ".hive-project.edn") (.deleteOnExit))]
    (spit manifest (pr-str {:project-id pid}))
    dir))

(defn- child-dir! [^java.io.File parent name]
  (doto (java.io.File. parent name) (.mkdirs) (.deleteOnExit)))

(defn- with-user-dir [dir f]
  (let [before (System/getProperty "user.dir")]
    (try
      (System/setProperty "user.dir" (str dir))
      (f)
      (finally
        (System/setProperty "user.dir" before)))))

(deftest ancestor-project-dir-prefers-the-nearest-manifest
  (let [root   (temp-dir)
        outer  (project! root "outer" "outer-id")
        inner  (project! outer "inner" "inner-id")
        nested (child-dir! inner "src")]
    (is (= (.getCanonicalPath inner)
           (scope/ancestor-project-dir nested)))
    (is (= "inner-id" (scope/ancestor-project-id nested)))))

(deftest matching-cwd-project-wins-over-an-ambiguous-sibling-id
  (testing "scope pid cannot silently jump to another workspace forest"
    (let [root    (temp-dir)
          wrong   (project! root "wrong-sibling" "duplicate-id")
          desired (project! root "desired" "duplicate-id")
          nested  (child-dir! desired "src")]
      ;; Both manifests intentionally declare the same id. `wrong` exists to
      ;; model the host registry ambiguity; cwd supplies the only safe tie-break.
      (is (.isDirectory wrong))
      (with-user-dir
        nested
        #(is (= (.getCanonicalPath desired)
                (config/scope->project-dir "duplicate-id")))))))

(deftest a-manifest-found-inside-a-linked-worktree-re-anchors-onto-the-main-checkout
  (testing "a worktree carries its own manifest copy; the index must not name it the project root"
    (let [root  (temp-dir)
          main  (project! root "ws" "ws-id")
          wt    (project! main ".claude/worktrees/feat" "ws-id")
          admin (child-dir! main ".git/worktrees/feat")
          reanchor @#'config/reanchor-worktree-dir]
      (spit (java.io.File. admin "commondir") "../..\n")
      (spit (java.io.File. admin "HEAD") "ref: refs/heads/feat/x\n")
      (spit (java.io.File. wt ".git") (str "gitdir: " (.getCanonicalPath admin) "\n"))
      (is (= (.getCanonicalPath main) (reanchor (.getCanonicalPath wt) "ws-id"))
          "the worktree's manifest root maps to the main checkout")
      (is (= (.getCanonicalPath main) (reanchor (.getCanonicalPath main) "ws-id"))
          "a main checkout stays itself")
      (is (= (.getCanonicalPath wt) (reanchor (.getCanonicalPath wt) "other-id"))
          "a worktree of a different project is never retargeted"))))

(deftest a-project-tree-entry-naming-a-worktree-roots-on-the-main-checkout
  (testing "CARTO-DETECT-POST-LAND-EMPTY: a tree scan rooted in a worktree must not move the bare id's root"
    (let [root  (temp-dir)
          main  (project! root "ws" "ws-id")
          wt    (project! main ".claude/worktrees/feat" "ws-id")
          other (project! main ".claude/worktrees/other" "other-id")
          admin (child-dir! main ".git/worktrees/feat")
          oadm  (child-dir! main ".git/worktrees/other")
          tree-dir @#'config/tree-project-dir]
      (doseq [[a w] [[admin wt] [oadm other]]]
        (spit (java.io.File. a "commondir") "../..\n")
        (spit (java.io.File. a "HEAD") "ref: refs/heads/feat/x\n")
        (spit (java.io.File. w ".git") (str "gitdir: " (.getCanonicalPath a) "\n")))
      (is (= (.getCanonicalPath main) (tree-dir "ws-id" (.getCanonicalPath wt)))
          "the worktree's manifest copy recorded under the project id answers the main checkout")
      (is (= (.getCanonicalPath main) (tree-dir "ws-id" (.getCanonicalPath main)))
          "a main-checkout entry is kept")
      (is (= (.getCanonicalPath other) (tree-dir "other-id" (.getCanonicalPath other)))
          "a worktree declaring another project keeps its own root")
      (is (nil? (tree-dir "ws-id" (str (.getCanonicalPath root) "/removed-worktree")))
          "an entry whose directory was removed (a landed worktree) answers nothing, so resolution falls through")
      (is (nil? (tree-dir "ws-id" nil))))))
