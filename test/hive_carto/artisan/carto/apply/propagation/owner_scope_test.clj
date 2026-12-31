;; A form-level re-projection of a file inside a linked worktree must key its
;; rows under that worktree's own scope id, never under the parent project's
;; (CARTO-PROPAGATION-OWNER-SCOPE, an earlier bug report).
;;
;; The fixture builds the on-disk SHAPE git leaves for a linked worktree (a
;; `.git` FILE -> admin dir -> `commondir`), so no process is spawned. The
;; ports are plain functions handed to the units under test; each one records
;; the project-id it was asked to work under, so nothing reaches a live store.
(ns hive-carto.artisan.carto.apply.propagation.owner-scope-test
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.artisan.carto.apply.propagation.edges :as edges]
            [hive-carto.artisan.carto.apply.propagation.snippets :as snippets])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(def ^:private pid "ownerscope-demo")
(def ^:private wt-scope (str pid "@feat~x"))
(def ^:private rel "src/demo/core.clj")
(def ^:private source "(ns demo.core)\n\n(defn greet [x] (str \"hello \" x))\n")

(defn- spit-file! [^java.io.File f ^String content]
  (io/make-parents f)
  (spit f content))

(defn- fixture
  "`<tmp>/main` (main checkout) and `<tmp>/wt` (its linked worktree on
   `feat/x`), both declaring `pid` and both holding `rel`."
  []
  (let [root     (.toFile (Files/createTempDirectory "carto-owner-scope"
                                                     (into-array FileAttribute [])))
        main     (io/file root "main")
        wt       (io/file root "wt")
        wt-admin (io/file main ".git" "worktrees" "wt1")]
    (spit-file! (io/file main ".git" "HEAD") "ref: refs/heads/main\n")
    (spit-file! (io/file main ".hive-project.edn") (pr-str {:project-id pid}))
    (spit-file! (io/file wt-admin "commondir") "../..\n")
    (spit-file! (io/file wt-admin "HEAD") "ref: refs/heads/feat/x\n")
    (spit-file! (io/file wt-admin "gitdir") (str (.getPath (io/file wt ".git")) "\n"))
    (spit-file! (io/file wt ".git") (str "gitdir: " (.getPath wt-admin) "\n"))
    (spit-file! (io/file wt ".hive-project.edn") (pr-str {:project-id pid}))
    (spit-file! (io/file main rel) source)
    (spit-file! (io/file wt rel) source)
    {:main (.getCanonicalPath main) :wt (.getCanonicalPath wt)}))

(defn- supersede-scopes
  "Run `snippets/supersede!` for a deletion in `file` under the caller scope
   `scope`, and answer the project-ids its ports were asked to work under.
   A deletion is used because it reaches the ports without writing a row."
  [file scope]
  (let [asked (atom #{})
        note! (fn [id] (swap! asked conj id))]
    (snippets/supersede!
     {:file          file
      :project-id    scope
      :changed-forms []
      :deleted-forms [{:qn "demo.core/gone"}]}
     {:query-entries (fn [_tags project-id & _] (note! project-id) [])
      :reconcile     (fn [{:keys [project-id]}] (note! project-id) {})})
    @asked))

(deftest supersede-keys-a-worktree-file-under-the-worktree-scope
  (let [{:keys [main wt]} (fixture)]
    (testing "a file in a linked worktree of the scope's project"
      (is (= #{wt-scope} (supersede-scopes (str wt "/" rel) pid))))
    (testing "the same file named through the worktree's own scope id"
      (is (= #{wt-scope} (supersede-scopes (str wt "/" rel) wt-scope))))
    (testing "a file in the main checkout keeps the caller's scope"
      (is (= #{pid} (supersede-scopes (str main "/" rel) pid))))))

(defn- edge-scopes
  "Run `edges/refresh-edges!` for `greet` in `file` and answer the project-ids
   its entry resolver was asked about."
  [file scope]
  (let [asked (atom #{})]
    (edges/refresh-edges!
     {:file file :changed-fns ["greet"] :scope scope}
     {:resolve-entry-id    (fn [_qn project-id] (swap! asked conj project-id) nil)
      :refresh-implements! (fn [& _] nil)
      :lsp-data            (fn [_] nil)})
    @asked))

(deftest edge-refresh-keys-a-worktree-file-under-the-worktree-scope
  (let [{:keys [main wt]} (fixture)]
    (testing "a file in a linked worktree of the scope's project"
      (is (= #{wt-scope} (edge-scopes (str wt "/" rel) pid))))
    (testing "a file in the main checkout keeps the caller's scope"
      (is (= #{pid} (edge-scopes (str main "/" rel) pid))))))
