;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.gone-worktree-write-test
  "A write scoped to a worktree that is gone changes nothing and says which
   worktree is missing.

   The index still answers such a scope with the parent's rows, whose files
   are the main checkout's, so a write that went through would land there.
   Every case runs in a temporary git repository, once with git's record of
   the worktree left behind and once with it pruned."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.artisan.carto.read.resolve :as resolve]
            [hive-carto.carto-editing.patch :as patch]
            [hive-carto.carto-editing.patch-apply :as patch-apply]
            [hive-carto.cartography.config :as config]
            [hive-carto.cartography.handlers.form-ops :as form-ops]
            [hive-carto.cartography.read-heal :as read-heal]
            [hive-carto.cartography.read-model :as read-model]
            [hive-carto.cartography.scan :as scan]
            [hive-carto.cartography.scan.tags :as tags]
            [hive-carto.cartography.scope :as scope]
            [hive-carto.cartography.store-breaker :as breaker]
            [hive-carto.cartography.tools :as tools]
            [hive-carto.runtime.ports :as ports]
            [hive-spi.memory.ports :as mem]
            [hive-test.fixtures :as fx]
            [hive-carto.carto-editing.patch-scope :as patch-scope]
            [hive-dsl.result :as r]
            [hive-contracts.registry :as contracts]
            [hive-contracts.ports :as hc-ports])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(def ^:private rel "src/acme/a.clj")
(def ^:private fresh-rel "src/acme/fresh.clj")
(def ^:private qn "acme.a/target")
(def ^:private new-body "(defn target [x] :mine)")
(def ^:private source
  "(ns acme.a)\n\n(defn target [x] (inc x))\n\n(defn kept [t] (target t))\n")

(defonce ^:private serial (atom 0))

(defn- put! [root path content]
  (let [f (io/file root path)] (io/make-parents f) (spit f content)))

(defn- delete-tree! [^java.io.File f]
  (when (.isDirectory f) (run! delete-tree! (.listFiles f)))
  (.delete f))

(defn- project
  "A temporary git repository `main` and its linked worktree on `feat/x`."
  []
  (let [root (.getCanonicalFile
              (.toFile (Files/createTempDirectory "carto-gone" (into-array FileAttribute []))))
        main (io/file root "main")
        wt   (io/file root "wt")
        pid  (str "gone-demo-" (swap! serial inc))]
    (put! main ".hive-project.edn" (pr-str {:project-id pid}))
    (put! main rel source)
    (fx/init-repo! main)
    (fx/git! main "add" ".")
    (fx/git! main "commit" "-q" "-m" "init")
    (fx/git! main "worktree" "add" "-q" "-b" "feat/x" (.getPath wt))
    {:root root :pid pid :wt-scope (str pid "@feat~x")
     :main (.getPath main) :wt (.getPath wt)}))

(defn- remove-worktree!
  "Delete the worktree's directory; `:pruned` also drops git's record of it."
  [{:keys [main wt]} how]
  (delete-tree! (io/file wt))
  (when (= :pruned how) (fx/git! main "worktree" "prune")))

(defn- rows
  "What a scan of the main checkout leaves for `rel`."
  [{:keys [pid main]}]
  (let [file (str main "/" rel)]
    [{:id (str pid "-target") :project-id pid :content "(defn target [x] (inc x))"
      :tags ["carto" "ns:acme.a" (str "qn:" qn) "name:target" "form:defn" "vis:public"
             (str "file:" file) "line:3"]}
     {:id (str pid "-hash") :project-id pid :content ""
      :tags ["carto" tags/perfile-hash-tag (tags/file-path-tag file)
             (str "sha:" (scan/file-content-hash file))]}]))

(defn- store [rows]
  (reify mem/IMemoryStore
    (connect! [_ _] true)
    (disconnect! [_] true)
    (connected? [_] true)
    (health-check [_] {:ok true})
    (add-entry! [_ entry] (:id entry))
    (get-entry [_ id] (first (filter #(= id (:id %)) rows)))
    (update-entry! [_ _id _updates] nil)
    (delete-entry! [_ _id] nil)
    (query-entries [_ {:keys [tags project-id project-ids]}]
      (let [pids (or (seq project-ids) (when project-id [project-id]))]
        (filterv #(and (or (nil? pids) (some #{(:project-id %)} pids))
                       (every? (set (:tags %)) tags))
                 rows)))
    (search-similar [_ _query _opts] rows)
    (supports-semantic-search? [_] true)
    (cleanup-expired! [_] {:count 0 :deleted-ids []})
    (entries-expiring-soon [_ _days _opts] [])
    (find-duplicate [_ _type _hash _opts] nil)
    (store-status [_] {:status :ok})
    (reset-store! [_] nil)))

(defn- in-project
  "Run `f` on a fresh project whose index holds the main checkout's rows."
  [f]
  (let [p (project)
        s (store (rows p))]
    (scope/clear-project-dir-cache!)
    (read-model/clear!)
    (resolve/clear-qn-cache!)
    (try
      (binding [breaker/*slots* (atom {})]
        (with-redefs [read-heal/maybe-heal! (fn [& _] nil)]
          (ports/with-ports {:memory/store (fn [_slot] s)} (f p))))
      (finally
        (scope/clear-project-dir-cache!)
        (delete-tree! (:root p))))))

(defn- body [result] (json/read-str (:text result) :key-fn keyword))

(defn- call [params] (body (tools/handle-codebase-map params)))

(defn- main-files
  "Every file of the main checkout except anything under its .git directory,
   as [path bytes]. A stray file (a .clj-kondo config, a temp, a partial
   write) therefore counts as a change to the main checkout, not only the
   source under src/."
  [{:keys [main]}]
  (into {}
        (for [^java.io.File f (file-seq (io/file main))
              :when (and (.isFile f)
                         (not (str/includes? (.getPath f) "/.git/")))]
          [(.getPath f)
           (vec (java.nio.file.Files/readAllBytes (.toPath f)))])))

(defn- writes
  "Every way a call can write under `scope`: by qn and by :file."
  [{:keys [main]} scope]
  (let [file (str main "/" rel)]
    {"write-form by qn"       {:command "write-form" :qn qn :new-body new-body}
     "write-form :file"       {:command "write-form" :qn qn :file file :new-body new-body}
     "write-form by line"     {:command "write-form" :file file :target-line 3 :new-body new-body}
     "delete-form by qn"      {:command "delete-form" :qn qn}
     "delete-form :file"      {:command "delete-form" :qn qn :file file}
     "insert-form :file"      {:command "insert-form" :file file :after qn :new-body "(def extra 1)"}
     "find-replace :file"     {:command "find-replace" :apply? true :file file :find "(inc x)" :replace "(dec x)"}
     "ns-edit :file"          {:command "ns-edit" :file file :op "add-require" :ns "clojure.set"}
     "rename-symbol by qn"    {:command "rename-symbol" :qn qn :new-name "renamed"}
     "raw-splice :file"       {:command "raw-splice" :apply? true :file file :start-line 3 :start-col 1
                               :end-line 3 :end-col 1 :new-text ";; x\n"}
     "create-file"            {:command "create-file" :path (str main "/" fresh-rel)
                               :content "(ns acme.fresh)\n"}
     "refactor-tx by qn"      {:command "refactor-tx" :skip-verify? true
                               :ops [{:op "write-form" :qn qn :new-body new-body}]}
     "refactor-tx delete"     {:command "refactor-tx" :skip-verify? true
                               :ops [{:op "delete-form" :qn qn}]}
     "refactor-tx :file"      {:command "refactor-tx" :skip-verify? true
                               :ops [{:op "write-form" :qn qn :file file :new-body new-body}]}
     "refactor-tx text op"    {:command "refactor-tx"
                               :ops [{:op "find-replace" :file file :find "(inc x)"
                                      :replace "(dec x)"}]}
     "multi"                  {:command "multi"
                               :ops [{:command "write-form" :qn qn :new-body new-body
                                      :scope scope}]}}))

(defn- names-the-gone-worktree?
  "True when `answer` names the scope and what is missing: the directory git
   still records, or the branch and checkout once the record is pruned."
  [{:keys [wt-scope main wt]} how answer]
  (let [text (pr-str answer)]
    (every? #(str/includes? text %)
            (cons wt-scope (if (= :pruned how) [main "feat/x"] [wt])))))

(defrecord WritingKondoTypes [writes]
  hc-ports/IKondoTypes
  (emit-types! [_ project-root _opts]
    (let [path (str project-root "/.clj-kondo/imports/metosin/malli-types-clj/config.edn")
          f    (io/file path)]
      (io/make-parents f)
      (spit f (pr-str {:imports [{:file path}]}))
      (swap! writes conj path)
      {:status :written :path path :ns-count 1 :fn-count 1})))

(defn- with-writing-kondo-types
  "Run `f` with a KondoTypes provider that really writes a file under the
   project root it is handed, and restore whatever provider was installed
   before. `f` receives the atom of paths written."
  [f]
  (let [prev   (contracts/provider :IKondoTypes)
        writes (atom [])]
    (contracts/register! :IKondoTypes (->WritingKondoTypes writes))
    (try
      (f writes)
      (finally
        (if (hc-ports/noop? prev)
          (contracts/unregister! :IKondoTypes)
          (contracts/register! :IKondoTypes prev))))))

(deftest a-write-under-a-gone-worktree-scope-changes-nothing
  (doseq [how   [:admin-left :pruned]
          label (keys (writes {} nil))]
    (testing (str label ", " (name how))
      (in-project
       (fn [{:keys [wt-scope] :as p}]
         (remove-worktree! p how)
         (let [before (main-files p)
               params (get (writes p wt-scope) label)
               answer (call (assoc params :scope wt-scope))]
           (is (= before (main-files p)) "the main checkout is untouched")
           (is (names-the-gone-worktree? p how answer) (pr-str answer))))))))

(deftest the-same-write-lands-while-the-worktree-is-there
  (in-project
   (fn [{:keys [wt-scope wt] :as p}]
     (let [before (main-files p)
           answer (call {:command "write-form" :qn qn :new-body new-body :scope wt-scope})]
       (is (true? (:ok answer)) (pr-str answer))
       (is (str/includes? (slurp (io/file wt rel)) new-body))
       (is (= before (main-files p)))))))

(deftest the-handlers-and-the-patch-boundary-refuse-on-their-own
  (doseq [how [:admin-left :pruned]]
    (testing (name how)
      (in-project
       (fn [{:keys [pid wt-scope main] :as p}]
         (remove-worktree! p how)
         (let [before (main-files p)
               file   (str main "/" rel)]
           (testing "worktree-write-refusal"
             (is (names-the-gone-worktree?
                  p how (config/worktree-write-refusal wt-scope file "write-form")))
             (is (nil? (config/worktree-write-refusal pid file "write-form"))
                 "the project's own scope still writes"))
           (testing "handlers"
             (doseq [answer [(body (form-ops/handle-semantic-write-form
                                    {:qn qn :scope wt-scope :new-body new-body}))
                             (body (form-ops/handle-semantic-delete-form
                                    {:qn qn :scope wt-scope}))]]
               (is (names-the-gone-worktree? p how (:error answer)) (pr-str answer))))
           (testing "apply-patch!"
             (let [res (patch-apply/apply-patch!
                        (patch/carto-patch :patch/create-file
                                           {:file (str main "/" fresh-rel)
                                            :ns-form "(ns acme.fresh)\n"})
                        {:scope wt-scope :skip-verify? true})]
               (is (= :patch/gone-worktree (:error res)) (pr-str res))
               (is (names-the-gone-worktree? p how res))))
           (is (= before (main-files p)))))))))

(deftest the-path-of-a-gone-worktree-does-not-stand-for-the-workspace-above-it
  (in-project
   (fn [{:keys [root main wt] :as p}]
     (put! root ".hive-project.edn" (pr-str {:project-id "gone-demo-workspace"}))
     (let [file (str main "/" rel)]
       (remove-worktree! p :admin-left)
       (is (= wt (config/scope-write-root wt)))
       (is (str/includes? (str (config/worktree-write-refusal wt file "write-form")) wt))
       (is (nil? (config/worktree-write-refusal (.getPath ^java.io.File root) file "write-form"))
           "the workspace's own path still bounds the workspace")))))

(deftest a-write-under-the-path-of-a-gone-worktree-changes-nothing
  (doseq [scope-key [:scope :directory]
          label     (remove #{"multi"} (keys (writes {} nil)))]
    (testing (str label ", " scope-key)
      (in-project
       (fn [{:keys [root wt] :as p}]
         ;; The workspace above both checkouts declares a project, so a walk
         ;; up from the missing path finds one that contains main.
         (put! root ".hive-project.edn" (pr-str {:project-id "gone-demo-workspace"}))
         (remove-worktree! p :pruned)
         (let [before (main-files p)
               answer (call (assoc (get (writes p wt) label) scope-key wt))]
           (is (= before (main-files p)) "the main checkout is untouched")
           (is (str/includes? (pr-str answer) (str wt " does not exist"))
               (pr-str answer))))))))

(deftest a-read-under-a-gone-worktree-scope-says-which-checkout-answered
  (doseq [how [:admin-left :pruned]]
    (testing (name how)
      (in-project
       (fn [{:keys [wt-scope wt main] :as p}]
         (remove-worktree! p how)
         (doseq [[label params]
                 [["read-form"       {:command "read-form" :qn qn}]
                  ["read-file"       {:command "read-file" :file (str main "/" rel)}]
                  ["structural-grep" {:command "structural-grep" :ns-pattern "acme.a"}]]]
           (let [answer (call (assoc params :scope wt-scope))
                 note   (:scope-note answer)]
             (is (string? note) (str label " carries a note: " (pr-str answer)))
             (is (str/includes? note "READ ANSWERED FROM ANOTHER CHECKOUT"))
             (is (str/includes? note wt-scope) (str label ": names the scope"))
             (is (str/includes? note main)
                 (str label ": names the main checkout that answered"))
             (is (str/includes? note "refused"))
             (if (= "read-form" label)
               (is (str/starts-with? (:file answer) main)
                   "the answer is main's row, which the note explains")))))))))

(deftest a-read-under-a-live-scope-carries-no-such-note
  (in-project
   (fn [{:keys [wt-scope pid wt] :as p}]
     (let [answer (call {:command "read-form" :qn qn :scope wt-scope})]
       (is (nil? (:scope-note answer)) (pr-str answer))
       (is (str/starts-with? (:file answer) wt) "the worktree's own copy answered"))
     (let [answer (call {:command "read-form" :qn qn :scope pid})]
       (is (nil? (:scope-note answer)) (pr-str answer))))))

(deftest claim-1-a-string-scopes-refuses-like-a-vector
  (doseq [how [:admin-left :pruned]]
    (testing (name how)
      (in-project
       (fn [{:keys [wt-scope main] :as p}]
         (remove-worktree! p how)
         (let [before (main-files p)
               file   (str main "/" rel)
               answer (call {:command "write-form" :qn qn :file file :new-body new-body
                             :scopes wt-scope})]
           (is (= before (main-files p)) "the main checkout is untouched")
           (is (names-the-gone-worktree? p how answer) (pr-str answer))))))))

(deftest claim-1-a-live-scope-with-a-gone-scopes-entry-refuses-either-way
  (doseq [[label params-of]
          [["live :scope, gone :scopes"
            (fn [{:keys [pid wt-scope]}] {:scope pid :scopes [wt-scope]})]
           ["gone :scope, live :scopes"
            (fn [{:keys [pid wt-scope]}] {:scope wt-scope :scopes [pid]})]
           ["gone :scope, live :scopes (string)"
            (fn [{:keys [pid wt-scope]}] {:scope wt-scope :scopes pid})]
           ["live :scope, gone :scopes (string)"
            (fn [{:keys [pid wt-scope]}] {:scope pid :scopes wt-scope})]]]
    (testing label
      (in-project
       (fn [{:keys [main] :as p}]
         (remove-worktree! p :pruned)
         (let [before (main-files p)
               file   (str main "/" rel)
               answer (call (merge {:command "write-form" :qn qn :file file :new-body new-body}
                                   (params-of p)))]
           (is (= before (main-files p)) "the main checkout is untouched")
           (is (string? (:error answer)) (pr-str answer))
           (is (names-the-gone-worktree? p :pruned answer) (pr-str answer))))))))

(deftest claim-2-a-gone-per-op-scope-in-refactor-tx-refuses-the-transaction
  (doseq [[label op-extra names-what]
          [["op :scope of the gone worktree"
            (fn [{:keys [wt-scope]}] {:scope wt-scope})
            (fn [{:keys [wt-scope main]}] [wt-scope main "feat/x"])]
           ["op :directory of the gone worktree"
            (fn [{:keys [wt]}] {:directory wt})
            ;; an absolute path that does not exist is refused by its path;
            ;; that refusal is deliberately left as it is (do not change)
            (fn [{:keys [wt]}] [wt "does not exist"])]
           ["op :scope with :file"
            (fn [{:keys [wt-scope main]}] {:scope wt-scope :file (str main "/" rel)})
            (fn [{:keys [wt-scope main]}] [wt-scope main "feat/x"])]
           ["op :directory with :file"
            (fn [{:keys [wt main]}] {:directory wt :file (str main "/" rel)})
            (fn [{:keys [wt]}] [wt "does not exist"])]]]
    (testing label
      (in-project
       (fn [{:keys [main pid] :as p}]
         (remove-worktree! p :pruned)
         (let [before (main-files p)
               answer (call {:command "refactor-tx" :scope pid :skip-verify? true
                             :ops [(merge {:op "write-form" :qn qn :new-body new-body}
                                          (op-extra p))]})
               text   (pr-str answer)]
           (is (= before (main-files p)) "the main checkout is untouched")
           (is (string? (:error answer)) (pr-str answer))
           (doseq [s (names-what p)]
             (is (str/includes? text s) (str "names " s ": " (pr-str answer))))))))))

(deftest claim-3-patch-scope-refuses-when-the-config-lookup-fails
  (testing "requiring-resolve throwing must refuse with :patch/gone-worktree-unresolved"
    (in-project
     (fn [{:keys [main wt-scope] :as p}]
       (remove-worktree! p :pruned)
       (let [before (main-files p)
             patch  {:adt/variant :patch/create-file
                     :file (str main "/" fresh-rel)
                     :ns-form "(ns acme.fresh)\n"}]
         (with-redefs [requiring-resolve
                       (fn [& _] (throw (ex-info "lookup-failed" {})))]
           (let [res (patch-scope/contain-patch wt-scope patch)]
             (is (r/err? res) (pr-str res))
             (is (= :patch/gone-worktree-unresolved (:error res)) (pr-str res))))
         (is (= before (main-files p)) "nothing written on main")))))
  (testing "requiring-resolve answering NIL (the var absent) must refuse the same way, not throw NPE"
    (in-project
     (fn [{:keys [main wt-scope] :as p}]
       (remove-worktree! p :pruned)
       (let [before (main-files p)
             patch  {:adt/variant :patch/create-file
                     :file (str main "/" fresh-rel)
                     :ns-form "(ns acme.fresh)\n"}]
         (with-redefs [requiring-resolve (fn [& _] nil)]
           (let [res (try (patch-scope/contain-patch wt-scope patch)
                          (catch Throwable t {:threw (ex-message t) :class (class t)}))]
             (is (not (:threw res)) (pr-str res))
             (is (r/err? res) (pr-str res))
             (is (= :patch/gone-worktree-unresolved (:error res)) (pr-str res))))
         (is (= before (main-files p)) "nothing written on main"))))))

(deftest claim-4-carto-verify-emit-types-under-a-gone-scope-writes-nothing
  (doseq [how [:admin-left :pruned]]
    (testing (name how)
      (in-project
       (fn [{:keys [wt] :as p}]
         (with-writing-kondo-types
          (fn [writes]
            ;; positive control: the provider really writes under a LIVE root
            (let [live (call {:command "carto_verify_emit-types" :scope wt})]
              (is (= "written" (:status live)) (pr-str live))
              (is (seq @writes) "the provider wrote a file under the live root")
              (is (every? #(str/starts-with? % (str wt "/")) @writes)
                  (str "written inside the live checkout only: " (pr-str @writes))))
            (reset! writes [])
            (remove-worktree! p how)
            (let [before (main-files p)
                  a (call {:command "carto_verify_emit-types" :scope (:wt-scope p)})]
              (is (= before (main-files p)) "nothing written in the main checkout")
              (is (empty? @writes) "the emitting handler never ran under a gone scope")
              (is (string? (:error a)) (pr-str a))
              (is (names-the-gone-worktree? p how a) (pr-str a))))))))))

(deftest claim-1-a-live-scope-with-a-gone-directory-refuses
  (doseq [how [:admin-left :pruned]
          [label dir-of names-worktree?]
          [[":directory = gone worktree path" (fn [{:keys [wt]}] wt) false]
           [":directory = scope id of gone worktree" (fn [{:keys [wt-scope]}] wt-scope) true]]]
    (testing (str label ", " (name how))
      (in-project
       (fn [{:keys [main pid] :as p}]
         (remove-worktree! p how)
         (let [before (main-files p)
               file   (str main "/" rel)
               answer (call (merge {:command "write-form" :qn qn :file file
                                    :new-body new-body :scope pid}
                                   {:directory (dir-of p)}))]
           (is (= before (main-files p)) "the main checkout is untouched")
           (is (string? (:error answer)) (pr-str answer))
           (if names-worktree?
             (is (names-the-gone-worktree? p how answer) (pr-str answer))
             ;; an absolute path that does not exist is refused by its path
             (is (str/includes? (pr-str answer) (str (dir-of p) " does not exist"))
                 (pr-str answer))))))))
  (testing "the same on an op inside refactor-tx"
    (doseq [how [:admin-left :pruned]
            dir-of [(fn [{:keys [wt]}] wt) (fn [{:keys [wt-scope]}] wt-scope)]]
      (in-project
       (fn [{:keys [main pid] :as p}]
         (remove-worktree! p how)
         (let [before (main-files p)
               answer (call {:command "refactor-tx" :scope pid :skip-verify? true
                             :ops [(merge {:op "write-form" :qn qn :new-body new-body}
                                          {:directory (dir-of p)})]})]
           (is (= before (main-files p)) "the main checkout is untouched")
           (is (string? (:error answer)) (pr-str answer))))))))

(deftest claim-2-a-string-encoded-branch-ops-refuses
  ;; Top-level :ops / :branches given as text are decoded at the boundary
  ;; (param-coerce), so those spellings are ALREADY refused; the open door is a
  ;; branch's own :ops given as text, which no layer decodes before the guard.
  (doseq [[label branch-ops-of]
          [["branch :ops as EDN string"
            (fn [{:keys [wt-scope main]}]
              (pr-str [{:op "write-form" :qn qn :file (str main "/" rel)
                        :new-body new-body :scope wt-scope}]))]
           ["branch :ops as JSON string"
            (fn [{:keys [wt-scope main]}]
              (json/write-str [{:op "write-form" :qn qn :file (str main "/" rel)
                                :new-body new-body :scope wt-scope}]))]]]
    (testing label
      (in-project
       (fn [{:keys [main pid] :as p}]
         (remove-worktree! p :pruned)
         (let [before (main-files p)
               answer (call {:command "speculate-branches" :scope pid
                             :branches [{:id "b" :ops (branch-ops-of p)}]})]
           (is (= before (main-files p)) "the main checkout is untouched")
           (is (string? (:error answer)) (pr-str answer))
           (is (names-the-gone-worktree? p :pruned answer) (pr-str answer))))))))

(deftest claim-3-nested-op-scopes-refuse-and-deep-nesting-is-walked
  (testing "refactor-tx op holding :ops or :branches of its own"
    (doseq [[label extra]
            [["op with inner :ops (EDN string)"
              (fn [{:keys [wt-scope]}]
                {:ops (pr-str [{:op "delete-form" :qn qn :scope wt-scope}])})]
             ["op with inner :ops (vector)"
              (fn [{:keys [wt-scope]}]
                {:ops [{:op "delete-form" :qn qn :scope wt-scope}]})]
             ["op with inner :branches"
              (fn [{:keys [wt-scope]}]
                {:branches [{:id "b" :ops [{:op "delete-form" :qn qn
                                            :scope wt-scope}]}]})]
             ["op with inner :branches, branch :ops as EDN string"
              (fn [{:keys [wt-scope]}]
                {:branches [{:id "b" :ops (pr-str [{:op "delete-form" :qn qn
                                                    :scope wt-scope}])}]})]]]
      (testing label
        (in-project
         (fn [{:keys [main pid] :as p}]
           (remove-worktree! p :pruned)
           (let [before (main-files p)
                 answer (call {:command "refactor-tx" :scope pid :skip-verify? true
                               :ops [(merge {:op "write-form" :qn qn :new-body new-body}
                                            (extra p))]})]
             (is (= before (main-files p)) "the main checkout is untouched")
             (is (string? (:error answer)) (pr-str answer))
             (is (names-the-gone-worktree? p :pruned answer) (pr-str answer))))))))
  (testing "multi carrying a refactor-tx op with a gone nested scope"
    (in-project
     (fn [{:keys [main pid] :as p}]
       (remove-worktree! p :pruned)
       (let [before (main-files p)
             answer (call {:command "multi"
                           :ops [{:command "refactor-tx" :scope pid :skip-verify? true
                                  :ops [{:op "write-form" :qn qn :new-body new-body
                                         :scope (:wt-scope p)}]}]})]
         (is (= before (main-files p)) "the main checkout is untouched")
         (is (names-the-gone-worktree? p :pruned answer) (pr-str answer)))))))

(deftest claim-4-unreadable-or-nested-scopes-refuse-without-throwing
  (doseq [label [:keyword :number :map]]
    (testing (str ":scopes as a " (name label))
      (in-project
       (fn [{:keys [main pid] :as p}]
         (remove-worktree! p :pruned)
         (let [before (main-files p)
               v (case label :keyword :kw :number 42 :map {:a 1})
               answer (try (call {:command "write-form" :qn qn :file (str main "/" rel)
                                  :new-body new-body :scope pid :scopes v})
                           (catch Throwable t {:threw (ex-message t)}))]
           (is (nil? (:threw answer)) (str "no exception: " (pr-str answer)))
           (is (= before (main-files p)) "the main checkout is untouched")
           (is (string? (:error answer)) (pr-str answer)))))))
  (testing ":scopes as a nested list naming the gone worktree"
    (in-project
     (fn [{:keys [main pid wt-scope] :as p}]
       (remove-worktree! p :pruned)
       (let [before (main-files p)
             answer (try (call {:command "write-form" :qn qn :file (str main "/" rel)
                                :new-body new-body :scope pid
                                :scopes [["x" wt-scope]]})
                         (catch Throwable t {:threw (ex-message t)}))]
         (is (nil? (:threw answer)) (str "no exception: " (pr-str answer)))
         (is (= before (main-files p)) "the main checkout is untouched")
         (is (string? (:error answer)) (pr-str answer)))))))

(deftest live-controls-answer-as-before
  (in-project
   (fn [{:keys [wt pid] :as p}]
     (testing "a live scope with a live :directory still writes"
       (let [answer (call {:command "write-form" :qn qn :file (str wt "/" rel)
                           :new-body new-body :scope pid :directory (str wt)})]
         (is (true? (:ok answer)) (pr-str answer))
         (is (str/includes? (slurp (io/file wt rel)) new-body))))
     (testing "a call with no scope, scoped by its absolute :file, still answers"
       (let [answer (call {:command "write-form" :qn qn :file (str wt "/" rel)
                           :new-body "(defn target [x] :no-scope)"})]
         (is (not= :error (:status answer)) (pr-str answer))))
     (testing "a bare project-id without @ still reads"
       (let [answer (call {:command "read-form" :qn qn :scope pid})]
         (is (nil? (:scope-note answer)) (pr-str answer)))))))
