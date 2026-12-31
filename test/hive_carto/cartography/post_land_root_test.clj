;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.post-land-root-test
  "CARTO-DETECT-POST-LAND-EMPTY, through the
   real wiring: the project-tree entry of a bare project-id can name a linked
   worktree (a tree scan rooted inside it records its manifest copy) or a
   worktree a land has since removed. Either way the id must root on the main
   checkout, the detector cache must key on that root, and churn must name
   files under the root the detect handler holds rows to.

   The fixture is the on-disk shape git produces (no git process), and the
   project tree is injected as a port; nothing is redefined."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.config :as cfg]
            [hive-carto.cartography.detectors.cache :as dcache]
            [hive-carto.cartography.detectors.churn :as churn]
            [hive-carto.cartography.detectors.core :as detectors]
            [hive-carto.cartography.handlers.detectors :as handler]
            [hive-carto.cartography.path-anchor :as anchor])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(defn- spit-file! [^java.io.File f ^String content]
  (io/make-parents f)
  (spit f content))

(defn- fixture
  "`main` (a main checkout), `live` (a linked worktree of it) and `gone` (a
   worktree path that no longer exists), all for project `pid`."
  [pid]
  (let [root  (.toFile (Files/createTempDirectory "carto-post-land" (into-array FileAttribute [])))
        main  (io/file root "main")
        live  (io/file root "wt-live")
        admin (io/file main ".git" "worktrees" "wt-live")]
    (spit-file! (io/file main ".git" "HEAD") "ref: refs/heads/main\n")
    (spit-file! (io/file main ".hive-project.edn") (pr-str {:project-id pid}))
    (spit-file! (io/file main "src" "a.clj") "(ns a)\n")
    (spit-file! (io/file admin "commondir") "../..\n")
    (spit-file! (io/file admin "HEAD") "ref: refs/heads/feat/x\n")
    (spit-file! (io/file live ".git") (str "gitdir: " (.getCanonicalPath admin) "\n"))
    (spit-file! (io/file live ".hive-project.edn") (pr-str {:project-id pid}))
    (spit-file! (io/file live "src" "a.clj") "(ns a)\n")
    {:main (.getCanonicalPath main)
     :live (.getCanonicalPath live)
     :gone (str (.getCanonicalPath root) "/wt-removed")}))

(defn- ports-naming
  "Ports whose project tree records `path` for `pid`; no index, no refresh."
  [pid path]
  {:project-by-id (fn [p] (when (= p pid) {:project/path path}))})

(defn- anchor-naming
  "A path anchor rooting `pid` through the real `scope->project-dir` over a
   tree that records `path`."
  [pid path]
  (let [ports (ports-naming pid path)]
    (reify anchor/IPathAnchor
      (-root [_ p] (cfg/scope->project-dir p ports))
      (-exists? [_ p] (.isFile (io/file (str p)))))))

(deftest a-tree-entry-naming-a-live-worktree-roots-on-main
  (let [pid (str "post-land-live-" (System/nanoTime))
        {:keys [main live]} (fixture pid)]
    (is (= main (cfg/scope->project-dir pid (ports-naming pid live))))))

(deftest a-tree-entry-naming-a-removed-worktree-falls-through-to-main
  (testing "a landed worktree's dead path never becomes the root"
    (let [pid (str "post-land-gone-" (System/nanoTime))
          {:keys [main gone]} (fixture pid)
          ;; with the tree's path dead, the index places the scope by a file
          ;; it holds under the main checkout
          ports (assoc (ports-naming pid gone)
                       :indexed-paths (fn [p _] (when (= p pid) [(str main "/src/a.clj")])))]
      (is (= main (cfg/scope->project-dir pid ports))))))

(deftest the-cache-key-follows-the-resolved-root
  (let [pid   (str "post-land-key-" (System/nanoTime))
        probe ::key-probe
        {:keys [main live]} (fixture pid)]
    (detectors/register! probe {:run-fn (fn [_] []) :footprint {:params-keys #{:scope}}})
    (try
      (let [key-under (fn [a] (binding [anchor/*anchor* a]
                                (dcache/build-cache-key probe pid {:scope pid})))
            other-root (reify anchor/IPathAnchor
                         (-root [_ _] live)
                         (-exists? [_ _] false))]
        (testing "the default root-of reads the bound anchor"
          (is (not= (key-under (anchor-naming pid live)) (key-under other-root))
              "a scope rooted on main and one rooted on the worktree key different entries")
          (is (= (key-under (anchor-naming pid live)) (key-under (anchor-naming pid main)))
              "a worktree entry and a main entry both root on main, so they share one")))
      (finally (detectors/unregister! probe)))))

(deftest churn-rows-survive-the-handler-scope-filter
  (testing "a tree entry naming a live worktree: churn's files lie under the handler's root"
    (let [pid (str "post-land-churn-" (System/nanoTime))
          {:keys [main live]} (fixture pid)
          a   (anchor-naming pid live)]
      (binding [anchor/*anchor* a]
        (let [repo-root ((deref #'churn/resolve-repo-root) pid nil nil)
              rows      [{:qn "a/__file__" :file (str repo-root "/src/a.clj")
                          :line 1 :reason "r" :confidence 0.5}]
              {kept :rows dropped :dropped} (handler/rows-in-scope pid rows)]
          (is (= main repo-root) "churn roots where the handler roots")
          (is (= 1 (count kept)))
          (is (= {} dropped)))))))
