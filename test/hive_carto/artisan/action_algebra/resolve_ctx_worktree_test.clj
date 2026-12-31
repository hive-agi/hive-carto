;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.resolve-ctx-worktree-test
  "action_plan / formula under a linked-worktree scope resolve the WORKTREE's
   copy of a file, never the main checkout's path a parent index row carries
.

   The fixture is the on-disk shape git produces for a linked worktree; the
   index is the injected definition port, answering the MAIN checkout's path
   the way a parent row does."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.artisan.action-algebra.resolve-ctx :as rc]
            [hive-carto.cartography.handlers.formulas :as formulas])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(def ^:private qn "demo.core/greet")
(def ^:private rel "src/demo/core.clj")
(def ^:private main-source "(ns demo.core)\n\n(defn greet [x] (str \"hello \" x))\n")
(def ^:private wt-source "(ns demo.core)\n\n(defn greet [x] (str \"hi \" x))\n")

(defn- spit-file! [^java.io.File f ^String content]
  (io/make-parents f)
  (spit f content))

(defn- fixture
  "`<tmp>/main` and its linked worktree `<tmp>/wt` (branch feat/x), both
   declaring one project-id; the two copies of `rel` differ so a test can
   tell which one was read."
  []
  (let [root     (.toFile (Files/createTempDirectory "carto-aa-wt" (into-array FileAttribute [])))
        main     (io/file root "main")
        wt       (io/file root "wt")
        wt-admin (io/file main ".git" "worktrees" "wt1")]
    (spit-file! (io/file main ".git" "HEAD") "ref: refs/heads/main\n")
    (spit-file! (io/file main ".hive-project.edn") (pr-str {:project-id "aa-wt-demo"}))
    (spit-file! (io/file wt-admin "commondir") "../..\n")
    (spit-file! (io/file wt-admin "HEAD") "ref: refs/heads/feat/x\n")
    (spit-file! (io/file wt-admin "gitdir") (str (.getPath (io/file wt ".git")) "\n"))
    (spit-file! (io/file wt ".git") (str "gitdir: " (.getPath wt-admin) "\n"))
    (spit-file! (io/file wt ".hive-project.edn") (pr-str {:project-id "aa-wt-demo"}))
    (spit-file! (io/file main rel) main-source)
    (spit-file! (io/file wt rel) wt-source)
    {:main (.getCanonicalPath main) :wt (.getCanonicalPath wt)}))

(defn- parent-row-port
  "Definition port answering the main checkout's path, as a parent row does."
  [main]
  (fn [_] [{:file (str main "/" rel)}]))

(deftest resolve-ctx-reads-the-worktree-copy
  (let [{:keys [main wt]} (fixture)
        ctx (rc/resolve-ctx {:qn qn :scope wt :verb :action/install-contract
                             :definition-fn (parent-row-port main)})]
    (testing ":file-of names the worktree's file"
      (is (= (str wt "/" rel) (get-in ctx [:file-of qn])) (pr-str (:file-of ctx))))
    (testing ":source is the worktree's body"
      (is (str/includes? (str (get-in ctx [:source qn])) "\"hi \"")
          (pr-str (:source ctx))))))

(deftest resolve-ctx-keeps-the-main-copy-under-the-main-scope
  (let [{:keys [main]} (fixture)
        ctx (rc/resolve-ctx {:qn qn :scope main :verb :action/install-contract
                             :definition-fn (parent-row-port main)})]
    (is (= (str main "/" rel) (get-in ctx [:file-of qn])))))

(deftest formula-source-fetcher-reads-the-worktree-copy
  (let [{:keys [main wt]} (fixture)
        fetched ((formulas/carto-source-fetcher wt (parent-row-port main)) qn)]
    (is (= (str wt "/" rel) (:file fetched)) (pr-str fetched))))
