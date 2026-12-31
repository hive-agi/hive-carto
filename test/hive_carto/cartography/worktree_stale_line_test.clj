;; A line-addressed write must land on the form the caller means, in the
;; checkout the caller means (tool an earlier bug report).
;;
;; Inside a linked worktree, write-form resolved a qn through the PARENT's
;; index row. The row's `file:` was moved into the worktree's copy, but when
;; the name lookup missed there (the worktree had renamed the form) the
;; resolver fell back to the row's `line:` tag, which was measured in the MAIN
;; checkout's bytes. Whatever form sat on that line in the worktree was
;; replaced. A relative :file on the positional path resolved against the
;; server's working directory, the main checkout, with the same effect.
;;
;; The fixture builds the on-disk SHAPE git produces, not a git repo, so no
;; process is spawned.
(ns hive-carto.cartography.worktree-stale-line-test
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.carto-editing.locate-leaf :as ll]
            [hive-carto.carto-editing.write-diff :as wdiff]
            [hive-carto.cartography.handlers.form-ops :as form-ops]
            [hive-carto.cartography.scan.tags :as tags]
            [hive-carto.cartography.scope :as scope]
            [hive-carto.cartography.write-target :as write-target]
            [hive-carto.runtime.ports :as ports]
            [hive-spi.memory.ports :as mem])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(def ^:private pid "wtstale-demo")
(def ^:private wt-scope (str pid "@feat~x"))
(def ^:private qn "demo.core/greet")
(def ^:private rel "src/demo/core.clj")

(def ^:private main-source
  "The main checkout: `greet` on line 3, where the parent's row places it."
  "(ns demo.core)\n\n(defn greet [x] (str \"hello \" x))\n")

(def ^:private wt-source
  "The worktree renamed `greet`: line 3 now holds a different form."
  "(ns demo.core)\n\n(defn salute [x] (str \"hail \" x))\n")

(defn- tmp-dir ^java.io.File []
  (.toFile (Files/createTempDirectory "carto-wt-stale" (into-array FileAttribute []))))

(defn- spit-file! [^java.io.File f ^String content]
  (io/make-parents f)
  (spit f content))

(defn- fixture
  "`<tmp>/main` (main checkout) and `<tmp>/wt` (its linked worktree on
   `feat/x`), both declaring `pid`; `rel` differs between them."
  []
  (let [root     (tmp-dir)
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
    (spit-file! (io/file main rel) main-source)
    (spit-file! (io/file wt rel) wt-source)
    {:main (.getCanonicalPath main) :wt (.getCanonicalPath wt)}))

(defn- parent-row
  "The row a parent-project scan leaves: `file:` names the MAIN checkout and
   `line:` is measured in the main checkout's bytes."
  [main]
  {:id         "entry-greet"
   :project-id pid
   :content    "(defn greet [x])"
   :tags       ["carto" (str "qn:" qn) "name:greet" "form:defn" "ns:demo.core"
                (str "file:" main "/" rel) "line:3"]})

(defn- index-store
  [main]
  (reify mem/IMemoryStore
    (get-entry [_ _id] nil)
    (query-entries [_ {:keys [tags]}]
      (cond
        (some #{(str "qn:" qn)} tags)
        [(parent-row main)]

        (some #{tags/perfile-hash-tag} tags)
        [{:id         "hash-demo-core"
          :project-id pid
          :content    ""
          :tags       ["carto" tags/perfile-hash-tag (tags/file-path-tag (str main "/" rel))]}]

        :else []))))

(defn- with-parent-index
  [{:keys [main]} f]
  (scope/clear-project-dir-cache!)
  (try
    (ports/with-ports {:memory/store (fn [_slot] (index-store main))}
      (f))
    (finally
      (scope/clear-project-dir-cache!))))

(defn- body [result]
  (json/read-str (:text result) :key-fn keyword))

(deftest a-row-whose-line-lands-on-another-form-is-stale
  (let [{:keys [main wt] :as fx} (fixture)]
    (with-parent-index fx
      (fn []
        (testing "the worktree's copy holds another form on the indexed line"
          (let [diag (wdiff/resolve-fn-name-to-location* qn wt-scope)]
            (is (nil? (:resolved/loc diag)) "never answers the form on that line")
            (is (= :resolved/index-stale (:resolved/miss diag)))
            (is (= (str wt "/" rel) (get-in diag [:resolved/data :file])))
            (is (= 3 (get-in diag [:resolved/data :indexed-line])))
            (is (str/includes? (get-in diag [:resolved/data :form-at-line]) "salute"))))
        (testing "the main checkout, whose bytes the row describes, still resolves"
          (let [loc (:resolved/loc (wdiff/resolve-fn-name-to-location* qn pid))]
            (is (= (str main "/" rel) (:file loc)))
            (is (= 3 (:line loc)))))))))

(deftest write-form-refuses-a-stale-line-instead-of-replacing-the-wrong-form
  (let [{:keys [main wt] :as fx} (fixture)
        new-body "(defn greet [x] (str \"hi \" x))"]
    (with-parent-index fx
      (fn []
        (let [res (body (form-ops/handle-semantic-write-form
                         {:qn qn :scope wt-scope :new-body new-body}))]
          (is (not (:ok res)))
          (is (str/includes? (str (:error res)) "refused (data-safety)"))
          (is (str/includes? (str (:error res)) "line 3")))
        (is (= wt-source (slurp (io/file wt rel))) "salute was not replaced")
        (is (= main-source (slurp (io/file main rel))) "the main checkout is untouched")
        (testing "the write-form entry point refuses the same way"
          (let [res (body (form-ops/handle-write-form
                           {:qn qn :scope wt-scope :new-body new-body}))]
            (is (str/includes? (str (:error res)) "refused (data-safety)"))
            (is (= wt-source (slurp (io/file wt rel))))))))))

(deftest the-line-fallback-checks-the-form-declares-the-indexed-name
  (let [{:keys [main wt]} (fixture)
        entry (parent-row main)]
    (is (nil? (ll/locate-leaf entry "demo.core/greet" (str wt "/" rel)))
        "the form on line 3 of the worktree's copy is salute, not greet")
    (is (= 3 (:line (ll/locate-leaf entry "demo.core/greet" (str main "/" rel)))))
    (is (some? (ll/stale-line-form entry qn (str wt "/" rel))))
    (is (nil? (ll/stale-line-form entry qn (str main "/" rel))))
    (testing "declares-name? reads past metadata and ignores docstring words"
      (is (ll/declares-name? {:form-str "(defn ^:private greet [x] x)"} "greet"))
      (is (ll/declares-name? {:form-str "(defmethod calc :premium [x] x)"} "calc::premium"))
      (is (not (ll/declares-name? {:form-str "(defmethod calc :premium [x] x)"} "calc"))
          "one method is not its multimethod")
      (is (not (ll/declares-name? {:form-str "(defn salute [greet] (greet 1))"} "greet"))
          "a parameter and a call are mentions")
      (is (not (ll/declares-name? {:form-str "(defn salute \"not greet\" [x] x)"} "greet")))
      (is (not (ll/declares-name? {:form-str "(defn salute [x] x)"} nil))))))

(deftest a-positional-write-never-resolves-against-the-server-cwd
  (let [{:keys [main wt] :as fx} (fixture)
        new-body "(defn salute [x] (str \"hey \" x))"]
    (with-parent-index fx
      (fn []
        (testing "a relative :file resolves in the checkout the scope names"
          (is (= {:file (str wt "/" rel)} (write-target/positional-target rel wt-scope)))
          (let [res (body (form-ops/handle-write-form
                           {:file rel :scope wt-scope :target-line 3
                            :new-body new-body :preview? true}))]
            (is (true? (:ok res)) (pr-str res))
            (is (str/includes? (str (:new-content res)) "hey"))))
        (testing "a relative :file under no checkout scope is refused"
          (let [res (body (form-ops/handle-write-form
                           {:file rel :target-line 3 :new-body new-body}))]
            (is (str/includes? (str (:error res)) "is relative"))))
        (testing "an absolute :file outside the scope's checkout is refused"
          (let [res (body (form-ops/handle-write-form
                           {:file (str main "/" rel) :scope wt-scope :target-line 3
                            :new-body new-body}))]
            (is (str/includes? (str (:error res)) "refused (data-safety)"))))
        (is (= wt-source (slurp (io/file wt rel))))
        (is (= main-source (slurp (io/file main rel))))))))
