(ns hive-carto.cartography.config-scope-lookup-read-count-test
  "`scope->project-dir` does not walk up from the current directory for a
   scope that is an absolute path or a worktree scope id."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.config :as config]
            [hive-carto.cartography.scope :as scope]
            [hive-carto.cartography.worktree :as wt])
  (:import [java.io File]))

(defn- tmp-dir ^File []
  (.getCanonicalFile
   (.toFile (java.nio.file.Files/createTempDirectory
             "carto-cfg-reads" (make-array java.nio.file.attribute.FileAttribute 0)))))

(defn- spit-file! [^File f content]
  (io/make-parents f)
  (spit f content))

(defn- delete-tree! [^File f]
  (when (.isDirectory f)
    (doseq [c (.listFiles f)] (delete-tree! c)))
  (.delete f))

(defn- cwd-walks
  "Run `(f)`; -> [answer {walks: {cwd-path count}}] counting every
   `ancestor-project-id`/`ancestor-project-dir` call on the current directory
   (the JVM's real `user.dir`, unchanged by the test)."
  [f]
  (let [cwd   (System/getProperty "user.dir")
        walks (atom 0)
        orig-id  scope/ancestor-project-id
        orig-dir scope/ancestor-project-dir]
    (with-redefs [scope/ancestor-project-id
                  (fn [p] (when (= (str p) cwd) (swap! walks inc)) (orig-id p))
                  scope/ancestor-project-dir
                  (fn [p] (when (= (str p) cwd) (swap! walks inc)) (orig-dir p))]
      (let [answer (f)]
        [answer @walks]))))

(def ^:private open-ports
  "Empty ports so no project-tree refresh or index lookup runs."
  {:project-by-id nil :indexed-paths nil :ensure-tree! nil})

(deftest an-absolute-path-does-not-walk-the-current-directory
  (let [root (tmp-dir)
        dir  (io/file root "proj")]
    (try
      (.mkdirs (io/file dir "src"))
      (spit-file! (io/file dir ".hive-project.edn") (pr-str {:project-id "cfg-walk-pid"}))
      (let [[answer walks] (cwd-walks #(config/scope->project-dir
                                         (.getPath dir) open-ports))]
        (is (= (.getPath dir) answer))
        (is (zero? walks) "no cwd manifest walk for an absolute path"))
      (finally (delete-tree! root)))))

(deftest a-worktree-scope-id-does-not-walk-for-its-own-pid
  (let [root (tmp-dir)
        main (io/file root "main")
        wtd  (io/file root "wt")
        adm  (io/file main ".git" "worktrees" "wt1")
        pid  "cfg-wt-pid"
        sid  (wt/scope-id pid "feat/x")
        ports {:project-by-id (fn [p] (when (= p pid) {:project/path (.getPath main)}))
               :indexed-paths nil :ensure-tree! nil}]
    (try
      (doto main (.mkdirs))
      (spit-file! (io/file main ".git" "HEAD") "ref: refs/heads/main\n")
      (spit-file! (io/file main ".hive-project.edn") (pr-str {:project-id pid}))
      (spit-file! (io/file adm "commondir") "../..\n")
      (spit-file! (io/file adm "HEAD") "ref: refs/heads/feat/x\n")
      (spit-file! (io/file adm "gitdir") (str (.getPath (io/file wtd ".git")) "\n"))
      (spit-file! (io/file wtd ".git") (str "gitdir: " (.getPath adm) "\n"))
      (spit-file! (io/file wtd ".hive-project.edn") (pr-str {:project-id pid}))
      (let [[answer walks] (cwd-walks #(config/scope->project-dir sid ports))]
        (is (= (.getPath wtd) answer))
        (is (<= walks 1)
            (str "no cwd manifest walk for the scope id itself; only its bare "
                 "parent id may walk: " walks)))
      (finally (delete-tree! root)))))

(deftest one-cwd-walk-per-bare-project-id-resolution
  (let [root   (tmp-dir)
        before (System/getProperty "user.dir")
        dir    (io/file root "pwdproj")]
    (try
      (.mkdirs dir)
      (System/setProperty "user.dir" (.getPath dir))
      (let [[answer walks] (cwd-walks #(config/scope->project-dir "cfg-pwd-pid" open-ports))]
        (is (string? answer))
        (is (<= walks 2) (str "at most one manifest walk: " walks)))
      (finally
        (System/setProperty "user.dir" before)
        (delete-tree! root)))))
