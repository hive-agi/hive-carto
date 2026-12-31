(ns hive-carto.cartography.refactor-tx-worktree-scope-test
  "refactor-tx under a linked-worktree scope: a qn-addressed write-form or
   delete-form op lands in the WORKTREE's copy of the file, never in the
   main checkout the index row names, and is refused (nothing written) when
   the worktree holds no copy. Tool frictions 20261023193818-0f508dac and
   20261025144457-616401b9: the tx path answered the main checkout's file
   and reported verified?=true.

   The fixture is the on-disk shape git produces for a linked worktree (as in
   worktree-reanchor-test); the index is stubbed at `cq/carto-definition`,
   answering the MAIN checkout's path the way a parent row does."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.carto-editing.queries :as cq]
            [hive-carto.cartography.handlers.refactor-tx :as tx])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(def ^:private qn "demo.core/greet")
(def ^:private rel "src/demo/core.clj")
(def ^:private source "(ns demo.core)\n\n(defn greet [x] (str \"hello \" x))\n")
(def ^:private new-body "(defn greet [x] (str \"hi \" x))")

(defn- spit-file! [^java.io.File f ^String content]
  (io/make-parents f)
  (spit f content))

(defn- fixture
  "`<tmp>/main` and its linked worktree `<tmp>/wt` (branch feat/x), both
   declaring one project-id and both holding `rel`."
  []
  (let [root     (.toFile (Files/createTempDirectory "carto-tx-wt" (into-array FileAttribute [])))
        main     (io/file root "main")
        wt       (io/file root "wt")
        wt-admin (io/file main ".git" "worktrees" "wt1")]
    (spit-file! (io/file main ".git" "HEAD") "ref: refs/heads/main\n")
    (spit-file! (io/file main ".hive-project.edn") (pr-str {:project-id "tx-wt-demo"}))
    (spit-file! (io/file wt-admin "commondir") "../..\n")
    (spit-file! (io/file wt-admin "HEAD") "ref: refs/heads/feat/x\n")
    (spit-file! (io/file wt-admin "gitdir") (str (.getPath (io/file wt ".git")) "\n"))
    (spit-file! (io/file wt ".git") (str "gitdir: " (.getPath wt-admin) "\n"))
    (spit-file! (io/file wt ".hive-project.edn") (pr-str {:project-id "tx-wt-demo"}))
    (spit-file! (io/file main rel) source)
    (spit-file! (io/file wt rel) source)
    {:main (.getCanonicalPath main) :wt (.getCanonicalPath wt)}))

(defn- body [result] (json/read-str (:text result) :key-fn keyword))

(defn- run-tx [scope op main]
  (with-redefs [cq/carto-definition (fn [_] [{:file (str main "/" rel)}])]
    (body (tx/handle-refactor-tx {:scope scope :skip-verify? true :ops [op]}))))

(deftest qn-write-form-lands-in-the-worktree-copy
  (let [{:keys [main wt]} (fixture)
        res (run-tx wt {:op "write-form" :qn qn :new-body new-body} main)]
    (is (true? (:ok? res)) (pr-str res))
    (is (str/includes? (slurp (io/file wt rel)) "\"hi \"") "the worktree copy changed")
    (is (= source (slurp (io/file main rel))) "the main checkout is untouched")
    (is (= [(str wt "/" rel)] (:files-changed res)) (pr-str res))))

(deftest qn-delete-form-lands-in-the-worktree-copy
  (let [{:keys [main wt]} (fixture)
        res (run-tx wt {:op "delete-form" :qn qn} main)]
    (is (true? (:ok? res)) (pr-str res))
    (is (not (str/includes? (slurp (io/file wt rel)) "greet")))
    (is (= source (slurp (io/file main rel))))))

(deftest a-worktree-without-its-own-copy-is-refused
  (testing "write-form"
    (let [{:keys [main wt]} (fixture)
          _   (io/delete-file (io/file wt rel))
          res (run-tx wt {:op "write-form" :qn qn :new-body new-body} main)]
      (is (false? (:ok? res)) (pr-str res))
      (is (str/includes? (str (:detail res) (:error res)) "refused (data-safety)") (pr-str res))
      (is (= source (slurp (io/file main rel))) "nothing was written to main")))
  (testing "delete-form"
    (let [{:keys [main wt]} (fixture)
          _   (io/delete-file (io/file wt rel))
          res (run-tx wt {:op "delete-form" :qn qn} main)]
      (is (false? (:ok? res)) (pr-str res))
      (is (= source (slurp (io/file main rel)))))))

(deftest an-explicit-file-still-wins
  (let [{:keys [main wt]} (fixture)
        res (run-tx wt {:op "write-form" :qn qn :file (str wt "/" rel) :new-body new-body} main)]
    (is (true? (:ok? res)) (pr-str res))
    (is (str/includes? (slurp (io/file wt rel)) "\"hi \""))
    (is (= source (slurp (io/file main rel))))))
