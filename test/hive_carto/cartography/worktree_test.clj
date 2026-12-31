;; The worktree domain: identity, path algebra and the on-disk shape git
;; leaves. Two fixtures:
;;
;;   fs-fixture   the FILES git writes for a linked worktree, hand-built, so
;;                detection is proven without a git binary or a process spawn
;;   git-fixture  a real repository with `git worktree add`, for the one
;;                collector that shells out (`git-delta`). Skipped, and said
;;                so, on a host without git.
(ns hive-carto.cartography.worktree-test
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-carto.cartography.worktree :as wt]
            [hive-carto.cartography.worktree.locate :as wt-locate]
            [malli.core :as m])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

;; =============================================================================
;; Domain
;; =============================================================================

(def ^:private gen-pid
  (gen/fmap #(apply str %)
            (gen/vector (gen/elements (seq "abcdefghijklmnopqrstuvwxyz0123456789-")) 1 12)))

(def ^:private gen-branch
  ;; git refnames: no `~`, no `@{`, no `..`, no leading `/`; slashes allowed
  (gen/fmap #(str/join "/" %)
            (gen/vector (gen/fmap #(apply str %)
                                  (gen/vector (gen/elements (seq "abcdefghijklmnopqrstuvwxyz0123456789-_.")) 1 8))
                        1 3)))

(defspec scope-id-roundtrips-through-parse 200
  (prop/for-all [pid gen-pid branch gen-branch]
    (let [id (wt/scope-id pid branch)]
      (and (not (str/includes? id "/"))
           (= {:parent-id pid :branch branch} (wt/parse-scope-id id))
           (wt/worktree-scope-id? id)
           (= pid (wt/parent-of id))))))

(deftest a-plain-project-id-is-not-a-worktree-scope
  (is (nil? (wt/parse-scope-id "hive-carto")))
  (is (not (wt/worktree-scope-id? "hive-carto")))
  (is (= "hive-carto" (wt/parent-of "hive-carto")))
  (is (nil? (wt/parse-scope-id nil)))
  (is (nil? (wt/parse-scope-id "@branch")) "an empty parent half is not an id")
  (is (nil? (wt/parse-scope-id "pid@")) "an empty branch half is not an id"))

(deftest the-slash-stand-in-is-reversible
  (is (= "feat~worktree~scope" (wt/encode-branch "feat/worktree/scope")))
  (is (= "feat/worktree/scope" (wt/decode-branch "feat~worktree~scope"))))

(deftest rebase-path-moves-only-what-lies-under-the-source-root
  (is (= "/wt/src/a.clj" (wt/rebase-path "/main" "/wt" "/main/src/a.clj")))
  (is (= "/wt" (wt/rebase-path "/main" "/wt" "/main")))
  (is (= "/elsewhere/a.clj" (wt/rebase-path "/main" "/wt" "/elsewhere/a.clj")))
  (is (= "/mainland/a.clj" (wt/rebase-path "/main" "/wt" "/mainland/a.clj"))
      "a root is a directory prefix, not a string prefix"))

(defspec rebase-path-is-its-own-inverse 100
  (prop/for-all [rel (gen/fmap #(str/join "/" %)
                               (gen/vector (gen/fmap #(apply str %)
                                                     (gen/vector gen/char-alpha 1 6))
                                           1 4))]
    (let [p (str "/main/" rel)]
      (= p (wt/rebase-path "/wt" "/main" (wt/rebase-path "/main" "/wt" p))))))

(deftest select-only-accepts-absolute-and-relative-spellings
  (let [paths ["/wt/a.zig" "/wt/b.zig" "/wt/c/d.rs"]]
    (is (= paths (wt/select-only "/wt" nil paths)) "nil selects everything")
    (is (= ["/wt/a.zig"] (wt/select-only "/wt" #{"a.zig"} paths)) "relative")
    (is (= ["/wt/c/d.rs"] (wt/select-only "/wt" #{"/wt/c/d.rs"} paths)) "absolute")
    (is (= [] (wt/select-only "/wt" #{} paths)) "an empty set selects nothing")
    (is (= ["a.zig"] (wt/select-only "/wt" #{"/wt/a.zig"} ["a.zig" "b.zig"]))
        "relative paths match an absolute selection too")))

(deftest delta-paths-drops-what-is-not-on-disk
  (let [exists? #{"/wt/kept.zig" "/wt/new.rs"}]
    (is (= #{"/wt/kept.zig" "/wt/new.rs"}
           (wt/delta-paths "/wt" {:changed ["kept.zig" "deleted.zig"] :untracked ["new.rs"]} exists?))
        "a deleted file has nothing to index")))

;; =============================================================================
;; fs fixture: the shape git writes, without git
;; =============================================================================

(defn- tmp-dir ^java.io.File []
  (.toFile (Files/createTempDirectory "carto-wt" (into-array FileAttribute []))))

(defn- spit-file! [^java.io.File f ^String content]
  (io/make-parents f)
  (spit f content))

(defn- fs-fixture
  "`<tmp>/main` with a `.git` DIRECTORY and `<tmp>/wt` with a `.git` FILE
   pointing at `<main>/.git/worktrees/wt1`, on branch `feat/x`."
  []
  (let [root  (tmp-dir)
        main  (io/file root "main")
        wt    (io/file root "wt")
        admin (io/file main ".git" "worktrees" "wt1")]
    (spit-file! (io/file main ".git" "HEAD") "ref: refs/heads/main\n")
    (spit-file! (io/file main ".hive-project.edn") (pr-str {:project-id "acme"}))
    (spit-file! (io/file admin "commondir") "../..\n")
    (spit-file! (io/file admin "HEAD") "ref: refs/heads/feat/x\n")
    (spit-file! (io/file admin "gitdir") (str (.getPath (io/file wt ".git")) "\n"))
    (spit-file! (io/file wt ".git") (str "gitdir: " (.getPath admin) "\n"))
    (spit-file! (io/file wt ".hive-project.edn") (pr-str {:project-id "acme"}))
    (spit-file! (io/file wt "src" "deep" "x.zig") "pub fn x() void {}\n")
    {:main (.getCanonicalPath main) :wt (.getCanonicalPath wt)}))

(deftest the-fs-collectors-read-the-shape-git-leaves
  (let [{:keys [main wt]} (fs-fixture)]
    (testing "a worktree root is found from any path inside it"
      (is (= wt (wt/nearest-worktree-root wt)))
      (is (= wt (wt/nearest-worktree-root (str wt "/src/deep"))))
      (is (= wt (wt/nearest-worktree-root (str wt "/src/deep/x.zig")))))
    (testing "a main checkout is not a worktree, and neither is nowhere"
      (is (nil? (wt/nearest-worktree-root main)))
      (is (nil? (wt/nearest-worktree-root (str main "/src"))))
      (is (nil? (wt/nearest-worktree-root nil)))
      (is (nil? (wt/nearest-worktree-root "/nonexistent/xyzzy"))))
    (testing "main root and branch come off the admin dir"
      (is (= main (wt/main-root-of wt)))
      (is (nil? (wt/main-root-of main)))
      (is (= "feat/x" (wt/branch-of wt)))
      (is (nil? (wt/branch-of main))))
    (testing "the main checkout enumerates its worktrees"
      (is (= [{:name "wt1" :dir wt :branch "feat/x"}] (wt/worktree-dirs-of main)))
      (is (= wt (wt-locate/locate-worktree main "feat/x")))
      (is (nil? (wt-locate/locate-worktree main "other")))
      (is (= [] (wt/worktree-dirs-of (.getPath (tmp-dir))))))))

(defn- nested-repo!
  "A main checkout at `<root>/<rel>` with one linked worktree on `branch`,
   placed INSIDE it at `.claude/worktrees/<name>`. -> the worktree's path."
  [^java.io.File root rel branch name]
  (let [main  (io/file root rel)
        wt    (io/file main ".claude" "worktrees" name)
        admin (io/file main ".git" "worktrees" name)]
    (spit-file! (io/file main ".git" "HEAD") "ref: refs/heads/main\n")
    (spit-file! (io/file admin "commondir") "../..\n")
    (spit-file! (io/file admin "HEAD") (str "ref: refs/heads/" branch "\n"))
    (spit-file! (io/file admin "gitdir") (str (.getPath (io/file wt ".git")) "\n"))
    (spit-file! (io/file wt ".git") (str "gitdir: " (.getPath admin) "\n"))
    (.getCanonicalPath wt)))

(deftest a-workspace-root-locates-the-worktree-of-a-nested-repository
  (let [root (tmp-dir)
        _    (spit-file! (io/file root ".hive-project.edn") (pr-str {:project-id "ws"}))
        wt   (nested-repo! root "svc" "feat/y" "w1")
        root (.getCanonicalPath root)]
    (testing "the manifest root has no .git of its own, the nested checkout does"
      (is (= [] (wt/worktree-dirs-of root)))
      (is (= [(str root "/svc")] (wt-locate/nested-checkouts root))))
    (testing "the worktree is found from the manifest root"
      (is (= wt (wt-locate/locate-worktree root "feat/y")))
      (is (nil? (wt-locate/locate-worktree root "feat/absent"))))
    (testing "the worktree's own root still answers directly"
      (is (= wt (wt-locate/locate-worktree (str root "/svc") "feat/y"))))))

(deftest a-branch-in-two-nested-repositories-is-ambiguous
  (let [root (tmp-dir)]
    (nested-repo! root "a" "feat/same" "w")
    (nested-repo! root "b" "feat/same" "w")
    (nested-repo! root "b2/deep" "feat/only-here" "w")
    (is (nil? (wt-locate/locate-worktree (.getCanonicalPath root) "feat/same"))
        "two candidates answer nil, never the first one found")
    (is (some? (wt-locate/locate-worktree (.getCanonicalPath root) "feat/only-here"))
        "a checkout two levels down is still found")))

(deftest nested-checkouts-does-not-walk-dot-or-build-directories
  (let [root (tmp-dir)]
    (spit-file! (io/file root ".hidden" "r" ".git" "HEAD") "x")
    (spit-file! (io/file root "node_modules" "r" ".git" "HEAD") "x")
    (spit-file! (io/file root "target" "r" ".git" "HEAD") "x")
    (spit-file! (io/file root "x" "y" "z" ".git" "HEAD") "x")
    (is (= [] (wt-locate/nested-checkouts (.getCanonicalPath root)))
        "dot, node_modules and target are skipped; depth 3 is beyond the bound")
    (is (= [] (wt-locate/nested-checkouts nil)))))

(deftest worktree-resident-paths-keeps-only-what-lies-under-a-worktree-root
  (let [roots ["/repo/.claude/worktrees/a" "/repo/.claude/worktrees/b"]]
    (is (= ["/repo/.claude/worktrees/a/src/x.clj" "/repo/.claude/worktrees/b/y.clj"]
           (wt/worktree-resident-paths
            roots
            ["/repo/src/x.clj"
             "/repo/.claude/worktrees/a/src/x.clj"
             "/repo/.claude/worktrees/ab/src/x.clj"
             "/repo/.claude/worktrees/b/y.clj"]))
        "a sibling whose name merely extends a root is not under it")
    (is (= [] (wt/worktree-resident-paths [] ["/repo/src/x.clj"]))
        "no roots, nothing resident")))

(deftest describe-answers-a-worktree-of-the-same-project-only
  (let [{:keys [main wt]} (fs-fixture)
        same   (fn [_] "acme")
        differ (fn [d] (if (= d main) "parent" "child"))]
    (testing "same project: a WorktreeScope, valid against its schema"
      (let [w (wt/describe wt {:project-id-fn same})]
        (is (m/validate wt/WorktreeScope w))
        (is (= {:parent-id "acme" :scope-id "acme@feat~x" :branch "feat/x"
                :main-dir main :worktree-dir wt}
               w))
        (is (= w (wt/describe (str wt "/src/deep/x.zig") {:project-id-fn same}))
            "a path inside the worktree describes the same worktree")))
    (testing "different projects: left alone"
      (is (nil? (wt/describe wt {:project-id-fn differ}))))
    (testing "not a worktree: nil, never a throw"
      (is (nil? (wt/describe main {:project-id-fn same})))
      (is (nil? (wt/describe nil {:project-id-fn same}))))))

(deftest a-detached-head-still-yields-a-stable-label
  (let [{:keys [main wt]} (fs-fixture)
        admin (io/file main ".git" "worktrees" "wt1")]
    (spit-file! (io/file admin "HEAD") "0123456789abcdef0123456789abcdef01234567\n")
    (is (= "detached-0123456789ab" (wt/branch-of wt)))
    (is (= "acme@detached-0123456789ab"
           (:scope-id (wt/describe wt {:project-id-fn (fn [_] "acme")}))))))

;; =============================================================================
;; git fixture: the delta
;; =============================================================================

(defn- git-available? []
  (try (zero? (:exit (shell/sh "git" "--version"))) (catch Throwable _ false)))

(defn- git! [dir & args]
  (let [{:keys [exit err] :as r}
        (apply shell/sh "git" "-C" (str dir)
               "-c" "user.name=carto" "-c" "user.email=carto@test" args)]
    (when-not (zero? exit)
      (throw (ex-info (str "git " (str/join " " args) " failed: " err) r)))
    r))

(defn- git-fixture
  "A real repository at `<tmp>/main` on `main`, with one tracked file and a
   tracked `.hive-project.edn`, and a linked worktree at `<tmp>/wt` on
   `feat/x` that modifies one tracked file, adds one untracked file and
   deletes one tracked file."
  []
  (let [root (tmp-dir)
        main (io/file root "main")
        wt   (io/file root "wt")]
    (.mkdirs main)
    (git! main "init" "-q" "-b" "main")
    (spit-file! (io/file main ".hive-project.edn") (pr-str {:project-id "acme"}))
    (spit-file! (io/file main "src" "kept.clj") "(ns kept)\n")
    (spit-file! (io/file main "src" "touched.clj") "(ns touched)\n")
    (spit-file! (io/file main "src" "gone.clj") "(ns gone)\n")
    (git! main "add" ".")
    (git! main "commit" "-q" "-m" "base")
    (git! main "worktree" "add" "-q" "-b" "feat/x" (.getPath wt))
    (spit (io/file wt "src" "touched.clj") "(ns touched) (defn f [])\n")
    (spit-file! (io/file wt "src" "fresh.clj") "(ns fresh)\n")
    (io/delete-file (io/file wt "src" "gone.clj"))
    {:main (.getCanonicalPath main) :wt (.getCanonicalPath wt)}))

(deftest git-delta-names-exactly-what-the-worktree-changed
  (if-not (git-available?)
    (is true "SKIPPED: no git on this host")
    (let [{:keys [main wt]} (git-fixture)
          delta (wt/git-delta main wt)]
      (is (m/validate wt/Delta delta))
      (is (= #{"src/touched.clj" "src/gone.clj"} (set (:changed delta)))
          "modified and deleted, relative to the worktree root")
      (is (= ["src/fresh.clj"] (:untracked delta)))
      (is (= #{(str wt "/src/touched.clj") (str wt "/src/fresh.clj")}
             (wt/delta-paths wt delta #(.isFile (io/file %))))
          "kept.clj is not in the delta: the parent's row answers for it")
      (testing "the real worktree is described like the hand-built one"
        (is (= {:parent-id "acme" :scope-id "acme@feat~x" :branch "feat/x"
                :main-dir main :worktree-dir wt}
               (wt/describe wt {:project-id-fn (fn [_] "acme")})))))))

(deftest git-delta-is-nil-not-empty-when-git-cannot-answer
  (let [d (.getPath (tmp-dir))]
    (is (nil? (wt/git-delta d d)) "not a repository: could not compute")))
