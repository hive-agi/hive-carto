(ns hive-carto.cartography.worktree-describe-read-count-test
  "`worktree/describe` reads the `.git` file once per call and each manifest
   once, on the hand-built on-disk shape git leaves."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.scope :as scope]
            [hive-carto.cartography.worktree :as wt])
  (:import [java.io File]))

(defn- tmp-dir ^File []
  (.getCanonicalFile
   (.toFile (java.nio.file.Files/createTempDirectory
             "carto-wt-describe" (make-array java.nio.file.attribute.FileAttribute 0)))))

(defn- spit-file! [^File f content]
  (io/make-parents f)
  (spit f content))

(defn- delete-tree! [^File f]
  (when (.isDirectory f)
    (doseq [c (.listFiles f)] (delete-tree! c)))
  (.delete f))

(defn- fs-fixture
  "`<root>/main` with a `.git` DIRECTORY and `<root>/wt` with a `.git` FILE
   pointing at `<main>/.git/worktrees/wt1`, on branch `feat/x`, both declaring
   `pid`."
  [root pid]
  (let [main  (io/file root "main")
        wtd   (io/file root "wt")
        admin (io/file main ".git" "worktrees" "wt1")]
    (spit-file! (io/file main ".git" "HEAD") "ref: refs/heads/main\n")
    (spit-file! (io/file main ".hive-project.edn") (pr-str {:project-id pid}))
    (spit-file! (io/file admin "commondir") "../..\n")
    (spit-file! (io/file admin "HEAD") "ref: refs/heads/feat/x\n")
    (spit-file! (io/file admin "gitdir") (str (.getPath (io/file wtd ".git")) "\n"))
    (spit-file! (io/file wtd ".git") (str "gitdir: " (.getPath admin) "\n"))
    (spit-file! (io/file wtd ".hive-project.edn") (pr-str {:project-id pid}))
    {:main main :wt (.getPath wtd)}))

(defn- reads-of
  "[answer, paths read through the byte reader] of `(f)`."
  [f]
  (let [seen      (atom [])
        read-file wt/*read-file*]
    (binding [wt/*read-file* (fn [^File file]
                               (swap! seen conj (.getPath file))
                               (read-file file))]
      (let [answer (f)]
        [answer @seen]))))

(deftest describe-reads-the-git-file-once-and-each-manifest-once
  (let [root (tmp-dir)
        {:keys [main wt]} (fs-fixture root "describe-pid")]
    (try
      (let [[w reads] (reads-of #(wt/describe wt {:project-id-fn scope/ancestor-project-id}))
            by-name   (frequencies (map (comp #(.getName ^File %) io/file) reads))]
        (is (= "describe-pid@feat~x" (:scope-id w)))
        (is (= (.getCanonicalPath main) (:main-dir w)))
        (is (= 1 (get by-name ".git")) "the .git file is read once")
        (is (= 1 (get by-name "commondir")))
        (is (= 1 (get by-name "HEAD")))
        (is (= 2 (get by-name ".hive-project.edn"))
            "one manifest read per checkout")
        (is (= 1 (get (frequencies reads) (str main "/.hive-project.edn"))))
        (is (= 1 (get (frequencies reads) (str wt "/.hive-project.edn")))))
      (finally (delete-tree! root)))))

(deftest a-detached-head-still-yields-a-stable-label
  (let [root (tmp-dir)
        {:keys [main wt]} (fs-fixture root "describe-detached")]
    (try
      (spit-file! (io/file main ".git" "worktrees" "wt1" "HEAD")
                  "0123456789abcdef0123456789abcdef01234567\n")
      (is (= "describe-detached@detached-0123456789ab"
             (:scope-id (wt/describe wt {:project-id-fn scope/ancestor-project-id}))))
      (finally (delete-tree! root)))))
