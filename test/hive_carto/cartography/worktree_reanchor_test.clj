;; A scope that NAMES a linked git worktree gets the worktree's own identity;
;; a bare project-id whose directory merely falls into one is re-anchored on
;; the main checkout.
;;
;; A worktree is a full checkout, so it carries its own TRACKED copy of
;; `.hive-project.edn` and therefore canonicalizes to the SAME project-id as
;; the main tree. Before 2026-09-11 a scan pointed at it wrote the worktree's
;; paths under the parent's identity key, and the worktree copy SHADOWED the
;; real file. The first fix re-anchored
;; every worktree scan onto the main checkout, which made the worktree's own
;; changes invisible and every worktree write a whole-scope rescan
;;. Now:
;;
;;   worktree PATH or `<pid>@<branch>`  -> its own key, its own root, :worktree
;;   bare pid resolving INTO a worktree -> the main checkout (cwd artefact)
;;   worktree of a DIFFERENT project    -> left alone
;;
;; The fixture builds the on-disk SHAPE git produces, not a git repo: detection
;; is pure filesystem reads, so nothing here spawns a process, and the test
;; still passes on a JVM whose spawn is broken.
(ns hive-carto.cartography.worktree-reanchor-test
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.config :as cfg]
            [hive-carto.cartography.worktree :as wt])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(defn- tmp-dir ^java.io.File []
  (.toFile (Files/createTempDirectory "carto-wt" (into-array FileAttribute []))))

(defn- spit-file! [^java.io.File f ^String content]
  (io/make-parents f)
  (spit f content))

(defn- fixture
  "Build `<tmp>/main` (a main checkout) and `<tmp>/wt` (a linked worktree of it
   on branch `feat/x`), both declaring `project-id`. `wt-project-id` overrides
   the worktree's own declaration so the different-project case can be
   exercised."
  ([project-id] (fixture project-id project-id))
  ([project-id wt-project-id]
   (let [root (tmp-dir)
         main (io/file root "main")
         wt   (io/file root "wt")
         wt-admin (io/file main ".git" "worktrees" "wt1")]
     ;; main checkout: .git is a DIRECTORY
     (spit-file! (io/file main ".git" "HEAD") "ref: refs/heads/main\n")
     (spit-file! (io/file main ".hive-project.edn")
                 (pr-str {:project-id project-id}))
     ;; the worktree's admin dir inside the main .git: commondir points back
     ;; at the main .git, HEAD names the branch, gitdir names the worktree
     (spit-file! (io/file wt-admin "commondir") "../..\n")
     (spit-file! (io/file wt-admin "HEAD") "ref: refs/heads/feat/x\n")
     (spit-file! (io/file wt-admin "gitdir") (str (.getPath (io/file wt ".git")) "\n"))
     ;; linked worktree: .git is a FILE holding a gitdir: pointer
     (spit-file! (io/file wt ".git") (str "gitdir: " (.getPath wt-admin) "\n"))
     (spit-file! (io/file wt ".hive-project.edn")
                 (pr-str {:project-id wt-project-id}))
     {:main (.getCanonicalPath main) :wt (.getCanonicalPath wt)})))

(deftest main-worktree-root-detects-a-linked-worktree
  (let [{:keys [main wt]} (fixture "wt-fixture")]
    (testing "a linked worktree resolves to its main checkout"
      (is (= main (cfg/main-worktree-root wt))))

    (testing "a main checkout is NOT a worktree, so it answers nil"
      (is (nil? (cfg/main-worktree-root main))
          "the discriminator is .git being a FILE, not a directory"))

    (testing "a directory with no .git at all answers nil, never throws"
      (is (nil? (cfg/main-worktree-root (.getPath (tmp-dir)))))
      (is (nil? (cfg/main-worktree-root "/nonexistent/path/xyzzy")))
      (is (nil? (cfg/main-worktree-root nil))))))

(deftest a-worktree-path-canonicalizes-to-its-own-scope-id
  (let [{:keys [main wt]} (fixture "wt-fixture")]
    (is (= "wt-fixture" (cfg/canonical-project-id main)))
    (is (= "wt-fixture@feat~x" (cfg/canonical-project-id wt))
        "nothing minted from a worktree path may land under the parent's key")
    (is (= "wt-fixture@feat~x" (cfg/canonical-project-id (str wt "/src")))
        "any path inside the worktree names the worktree")
    (is (= "wt-fixture@feat~x" (cfg/canonical-project-id "wt-fixture@feat~x"))
        "a scope id is a short name and passes through")))

(deftest scan-scope-gives-a-named-worktree-its-own-identity
  (let [{:keys [main wt]} (fixture "wt-fixture")]
    (testing "scanning the worktree BY PATH indexes the worktree under its own key"
      (let [r (cfg/resolve-scan-scope wt)]
        (is (= "wt-fixture@feat~x" (:project-id r)))
        (is (= wt (:project-dir r)))
        (is (= {:parent-id "wt-fixture" :scope-id "wt-fixture@feat~x" :branch "feat/x"
                :main-dir main :worktree-dir wt}
               (:worktree r))
            "the scan reads its delta from this")))

    (testing "scanning the worktree BY SCOPE ID resolves the same way"
      ;; the scope id names the parent; the parent's root must be resolvable,
      ;; which for a temp dir means the pwd fallback, so pin user.dir there
      (let [prev (System/getProperty "user.dir")]
        (try
          (System/setProperty "user.dir" main)
          (let [r (cfg/resolve-scan-scope "wt-fixture@feat~x")]
            (is (= "wt-fixture@feat~x" (:project-id r)))
            (is (= wt (:project-dir r)))
            (is (= wt (:worktree-dir (:worktree r)))))
          (finally (System/setProperty "user.dir" prev)))))

    (testing "scanning the main checkout is untouched"
      (let [r (cfg/resolve-scan-scope main)]
        (is (= "wt-fixture" (:project-id r)))
        (is (= main (:project-dir r)))
        (is (nil? (:worktree r)))))))

(deftest a-bare-pid-that-falls-into-a-worktree-is-reanchored-on-main
  ;; the cwd artefact: the server runs inside the worktree and the caller
  ;; names the PROJECT, so the project is what gets scanned
  (let [{:keys [main wt]} (fixture "wt-fixture")
        prev (System/getProperty "user.dir")]
    (try
      (System/setProperty "user.dir" wt)
      (let [r (cfg/resolve-scan-scope "wt-fixture")]
        (is (= "wt-fixture" (:project-id r)) "the identity key is the project's")
        (is (= main (:project-dir r)) "and the root is the main checkout's")
        (is (nil? (:worktree r))))
      (finally (System/setProperty "user.dir" prev)))))

(deftest a-worktree-of-a-DIFFERENT-project-is-left-alone
  ;; Both mappings are only safe when both trees agree on identity. If the
  ;; worktree declares its own project, retargeting it would silently scan
  ;; somebody else's source, which is worse than the bug being fixed.
  (let [{:keys [main wt]} (fixture "parent-proj" "child-proj")]
    (is (= main (cfg/main-worktree-root wt))
        "detection still succeeds: it is a worktree either way")
    (is (= "child-proj" (cfg/canonical-project-id wt))
        "but it keeps its own declared identity")
    (is (= wt (:project-dir (cfg/resolve-scan-scope wt)))
        "and the scan root stays put")
    (is (nil? (:worktree (cfg/resolve-scan-scope wt))))))

(deftest rebase-into-worktree-answers-the-worktree-copy
  (let [{:keys [main wt]} (fixture "wt-fixture")
        rel  "src/a.clj"]
    (spit-file! (io/file main rel) "(ns a)\n")
    (spit-file! (io/file wt rel) "(ns a)\n")
    (testing "a worktree scope moves a main-checkout file onto the worktree"
      (is (= (str wt "/" rel) (cfg/rebase-into-worktree wt (str main "/" rel)))))
    (testing "a file the worktree does not hold stays where the index put it"
      (is (= (str main "/src/only-main.clj")
             (cfg/rebase-into-worktree wt (str main "/src/only-main.clj")))))
    (testing "a non-worktree scope changes nothing"
      (is (= (str main "/" rel) (cfg/rebase-into-worktree main (str main "/" rel))))
      (is (= (str main "/" rel) (cfg/rebase-into-worktree nil (str main "/" rel)))))
    (testing "the worktree's helpers agree with config's"
      (is (= wt (wt/nearest-worktree-root (str wt "/src")))))))
