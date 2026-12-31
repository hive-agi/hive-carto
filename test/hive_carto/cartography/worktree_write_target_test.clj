;; The WRITE half of a worktree scope: a mutation addressed to a worktree lands
;; in the worktree.
;;
;; A worktree scope inherits its parent's index, so a form the worktree did
;; not touch resolves to the PARENT's row, whose `file:` tag is the main
;; checkout's path. Before 2026-09-21 write-form took that path as its target
;; and wrote into the main checkout -- a peer's working tree on another
;; branch -- while reporting success.
;;
;;   resolver   a located file is moved to the worktree's copy
;;   guard      a worktree-scoped mutation whose target lies outside the
;;              worktree root is refused before anything is written
;;
;; The fixture builds the on-disk SHAPE git produces, not a git repo, so no
;; process is spawned.
(ns hive-carto.cartography.worktree-write-target-test
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.carto-editing.write-diff :as wdiff]
            [hive-carto.cartography.config :as cfg]
            [hive-carto.cartography.handlers.form-ops :as form-ops]
            [hive-carto.runtime.ports :as ports]
            [hive-spi.memory.ports :as mem]
            [hive-carto.cartography.scope :as scope]
            [hive-carto.cartography.scan.tags :as tags]
            [hive-shape.fs.ops :as file-ops])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(def ^:private pid "wtwrite-demo")
(def ^:private wt-scope (str pid "@feat~x"))
(def ^:private qn "demo.core/greet")
(def ^:private rel "src/demo/core.clj")
(def ^:private source "(ns demo.core)\n\n(defn greet [x] (str \"hello \" x))\n")

(defn- tmp-dir ^java.io.File []
  (.toFile (Files/createTempDirectory "carto-wt-write" (into-array FileAttribute []))))

(defn- spit-file! [^java.io.File f ^String content]
  (io/make-parents f)
  (spit f content))

(defn- fixture
  "`<tmp>/main` (main checkout) and `<tmp>/wt` (its linked worktree on
   `feat/x`), both declaring `pid` and both holding `rel`."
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
    (spit-file! (io/file main rel) source)
    (spit-file! (io/file wt rel) source)
    {:main (.getCanonicalPath main) :wt (.getCanonicalPath wt)}))

(defn- parent-row
  "The row a parent-project scan leaves: `file:` names the MAIN checkout."
  [main]
  {:id         "entry-greet"
   :project-id pid
   :content    "(defn greet [x] (str \"hello \" x))"
   :tags       ["carto" (str "qn:" qn) (str "file:" main "/" rel) "ns:demo.core"]})

(defn- index-store
  "A :carto store holding what a parent-project scan leaves: the row for `qn`,
   and a per-file hash row, both naming the MAIN checkout. The hash row is how
   `cfg/scope->project-dir` places `pid` (its index-derived rung)."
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
  "Run `f` with the :memory/store port answering from the parent's index, so
   every lookup of `qn` returns the parent's row and `pid` resolves to the
   main checkout."
  [{:keys [main]} f]
  (scope/clear-project-dir-cache!)
  (try
    (ports/with-ports {:memory/store (fn [_slot] (index-store main))}
      (f))
    (finally
      (scope/clear-project-dir-cache!))))

(defn- body [result]
  (json/read-str (:text result) :key-fn keyword))

(deftest the-resolver-answers-a-worktree-scope-with-the-worktrees-copy
  (let [{:keys [main wt] :as fx} (fixture)]
    (with-parent-index fx
      (fn []
        (testing "a worktree scope id moves the parent's file into the worktree"
          (let [loc (:resolved/loc (wdiff/resolve-fn-name-to-location* qn wt-scope))]
            (is (= (str wt "/" rel) (:file loc)))
            (is (= 3 (:line loc)))))
        (testing "a path inside the worktree does the same"
          (is (= (str wt "/" rel)
                 (:file (:resolved/loc (wdiff/resolve-fn-name-to-location* qn wt))))))
        (testing "the parent's own scope still answers the main checkout"
          (is (= (str main "/" rel)
                 (:file (:resolved/loc (wdiff/resolve-fn-name-to-location* qn pid))))))))))

(deftest worktree-write-refusal-bounds-a-mutation-to-the-worktree-root
  (let [{:keys [main wt] :as fx} (fixture)]
    (with-parent-index fx
      (fn []
        (is (nil? (cfg/worktree-write-refusal wt-scope (str wt "/" rel) "write-form")))
        (is (str/includes? (str (cfg/worktree-write-refusal wt-scope (str main "/" rel) "write-form"))
                           "refused (data-safety)"))
        (is (some? (cfg/worktree-write-refusal wt-scope nil "write-form"))
            "no target at all is not a target inside the worktree")
        (is (nil? (cfg/worktree-write-refusal pid (str main "/" rel) "write-form"))
            "a plain project scope never refuses")))))

(deftest a-refusal-under-a-worktree-path-names-the-worktree-scope-id
  (let [{:keys [main wt] :as fx} (fixture)]
    (with-parent-index fx
      (fn []
        (let [msg (str (cfg/worktree-write-refusal wt (str main "/" rel) "write-form"))]
          (is (str/includes? msg "refused (data-safety)"))
          (is (str/includes? msg (str "pass scope=\"" wt-scope "\""))
              "the remedy names the worktree's own scope id"))
        (testing "a refusal under the scope id itself does not repeat it"
          (is (not (str/includes? (str (cfg/worktree-write-refusal wt-scope (str main "/" rel) "write-form"))
                                  "pass scope="))))))))

(deftest write-form-on-a-worktree-scope-never-touches-the-main-checkout
  (let [{:keys [main wt] :as fx} (fixture)
        new-body "(defn greet [x] (str \"hi \" x))"]
    (with-parent-index fx
      (fn []
        (testing "a qn-only write under the worktree scope targets the worktree's copy"
          (let [res (body (form-ops/handle-semantic-write-form
                           {:qn qn :scope wt-scope :new-body new-body :preview? true}))]
            (is (true? (:ok res)))
            (is (= (str wt "/" rel) (:file res)))))
        (testing "when the worktree has no copy, the write is refused, not redirected"
          (io/delete-file (io/file wt rel))
          (let [res (body (form-ops/handle-semantic-write-form
                           {:qn qn :scope wt-scope :new-body new-body}))]
            (is (str/includes? (str (:error res)) "refused (data-safety)"))
            (is (= source (slurp (io/file main rel))) "the main checkout is untouched")))
        (testing "delete-form is bounded the same way"
          (let [res (body (form-ops/handle-semantic-delete-form
                           {:qn qn :scope wt-scope :preview? true}))]
            (is (str/includes? (str (:error res)) "refused (data-safety)"))
            (is (= source (slurp (io/file main rel))))))))))

(deftest a-dry-run-spelling-never-writes
  (let [{:keys [main wt] :as fx} (fixture)
        new-body "(defn greet [x] (str \"hi \" x))"
        wt-file  (io/file wt rel)]
    (with-parent-index fx
      (fn []
        (testing "write-form :dry-run under a worktree scope previews the worktree's copy"
          (let [res (body (form-ops/handle-write-form
                           {:qn qn :scope wt-scope :new-body new-body :dry-run true}))]
            (is (true? (:preview? res)))
            (is (= (str wt "/" rel) (:file res)))
            (is (= source (slurp wt-file)))
            (is (= source (slurp (io/file main rel))))))
        (testing "every dry-run spelling, bool or string, on the positional path"
          (doseq [k [:dry-run :dry-run? :dry_run :dryRun]
                  v [true "true"]]
            (form-ops/handle-write-form
             {:file (str wt-file) :target-line 3 :new-body new-body k v})
            (is (= source (slurp wt-file)) (str k " " (pr-str v) " wrote"))))
        (testing "delete-form and insert-form honour it too"
          (form-ops/handle-delete-form {:file (str wt-file) :qn qn :dry-run true})
          (is (= source (slurp wt-file)))
          (form-ops/handle-insert-form {:file (str wt-file) :new-body "(def extra 1)" :dry_run "true"})
          (is (= source (slurp wt-file))))))))

(defn- unindexed-store
  "A :carto store where the parent's scan left only the per-file hash row (so
   `pid` still places at the main checkout) and NO row for `qn`: the index
   misses, as it does when the vector store is not answering."
  [main]
  (reify mem/IMemoryStore
    (get-entry [_ _id] nil)
    (query-entries [_ {:keys [tags]}]
      (if (some #{tags/perfile-hash-tag} tags)
        [{:id         "hash-demo-core"
          :project-id pid
          :content    ""
          :tags       ["carto" tags/perfile-hash-tag (tags/file-path-tag (str main "/" rel))]}]
        []))))

(deftest an-explicit-file-in-the-worktree-wins-over-the-ns-guess-on-an-index-miss
  ;; an earlier bug report: with the qn unindexed, the ns->file
  ;; guess answered the MAIN checkout's copy and the worktree refusal rejected
  ;; the write, although :file named the worktree's own copy. The guess is
  ;; pinned to the main checkout here, which is what it answered live.
  (let [{:keys [main wt]} (fixture)
        wt-file   (str wt "/" rel)
        main-file (str main "/" rel)
        new-body  "(defn greet [x] (str \"hi \" x))"]
    (scope/clear-project-dir-cache!)
    (try
      (with-redefs [file-ops/fallback-resolve (fn [_qn _pid] {:file main-file :line 3})]
        (ports/with-ports {:memory/store (fn [_slot] (unindexed-store main))}
          (testing "preview names the worktree's copy"
            (let [res (body (form-ops/handle-semantic-write-form
                             {:qn qn :scope wt-scope :file wt-file :new-body new-body :preview? true}))]
              (is (nil? (:error res)) (str (:error res)))
              (is (= wt-file (:file res)))))
          (testing "apply writes the worktree's copy and leaves the main checkout alone"
            (let [res (body (form-ops/handle-semantic-write-form
                             {:qn qn :scope wt-scope :file wt-file :new-body new-body}))]
              (is (nil? (:error res)) (str (:error res)))
              (is (str/includes? (slurp wt-file) "hi "))
              (is (= source (slurp main-file)))))
          (testing "without :file the guess still lands on the main checkout and is refused"
            (let [res (body (form-ops/handle-semantic-write-form
                             {:qn qn :scope wt-scope :new-body new-body}))]
              (is (str/includes? (str (:error res)) "refused (data-safety)"))))
          (testing "a :file outside the worktree is refused, never written"
            (let [res (body (form-ops/handle-semantic-write-form
                             {:qn qn :scope wt-scope :file main-file :new-body new-body}))]
              (is (str/includes? (str (:error res)) "refused (data-safety)"))
              (is (= source (slurp main-file)))))))
      (finally
        (scope/clear-project-dir-cache!)))))
