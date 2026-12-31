;; worktree enter/list/leave against a temp multi-repo workspace: a plain
;; directory (NOT a git repo) holding one real git repository. The index is
;; never touched: :sync-fn and :purge-fn are injected recorders.
(ns hive-carto.cartography.worktree-enter-test
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-carto.cartography.config :as config]
            [hive-carto.cartography.handlers.worktree :as handler]
            [hive-carto.cartography.tools :as tools]
            [hive-carto.cartography.worktree :as wt]
            [hive-carto.cartography.worktree-enter :as adapter]
            [hive-carto.worktree.port :as port]
            [malli.core :as m])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(def ^:dynamic *ws* nil)

(defn- git! [dir & args]
  (let [{:keys [exit err]} (apply shell/sh "git" "-c" "user.email=t@t" "-c" "user.name=t"
                                  "-c" "init.defaultBranch=main" "-C" (str dir) args)]
    (when-not (zero? exit) (throw (ex-info (str "git " args ": " err) {})))))

(defn- git-available? []
  (try (zero? (:exit (shell/sh "git" "--version"))) (catch Throwable _ false)))

(defn- delete-tree! [^java.io.File f]
  (when (.isDirectory f) (run! delete-tree! (.listFiles f)))
  (.delete f))

(defn- make-workspace []
  (let [ws   (.getCanonicalPath (.toFile (Files/createTempDirectory "carto-wt-ws" (make-array FileAttribute 0))))
        repo (io/file ws "alpha")]
    (.mkdirs (io/file repo "src" "alpha"))
    (spit (io/file repo ".hive-project.edn") "{:project-id \"alpha\"}\n")
    (spit (io/file repo "src" "alpha" "core.clj") "(ns alpha.core)\n(defn f [] 1)\n")
    (git! repo "init" "-q")
    (git! repo "add" ".")
    (git! repo "commit" "-q" "-m" "init")
    ws))

(use-fixtures :each
  (fn [t]
    (if (git-available?)
      (let [ws (make-workspace)]
        (try (binding [*ws* ws] (t))
             (finally (delete-tree! (io/file ws)))))
      (println "SKIP worktree-enter-test: no git on this host"))))

(defn- recorder []
  (let [calls (atom [])]
    [calls (fn [x] (swap! calls conj x) {:recorded x})]))

(defn- port-with [& {:as opts}]
  (adapter/make-port (merge {:root-fn (constantly nil)} opts)))

(deftest enter-creates-a-worktree-of-a-nested-repo-under-a-non-git-root
  (let [[syncs sync-fn] (recorder)
        p   (port-with :sync-fn sync-fn)
        res (port/enter! p {:workspace *ws* :repo "alpha" :branch "feat/x"})
        ok  (:ok res)]
    (is (m/validate (port/result-schema port/WorktreeInfo) res))
    (is (some? ok) (pr-str res))
    (testing "location derives from the git common dir, never $HOME"
      (is (= (str *ws* "/.worktrees/alpha/feat~x") (:path ok)))
      (is (.isFile (io/file (:path ok) "src" "alpha" "core.clj"))))
    (is (= "feat/x" (:branch ok)))
    (is (= (str *ws* "/alpha") (:repo ok)))
    (is (re-matches #"[0-9a-f]{40}" (str (:base ok))) "base is the fork point")
    (is (:created? ok))
    (testing "scope is derived from the parent and agrees with carto's own derivation"
      (is (= "alpha" (:parent-id ok)))
      (is (= "alpha@feat~x" (:scope-id ok)))
      (is (= (:scope-id ok) (config/canonical-project-id (:path ok))))
      (is (= (:path ok) (:worktree-dir (config/worktree-of-scope (:path ok))))))
    (testing "the worktree is delta-synced once, with its own row"
      (is (= 1 (count @syncs)))
      (is (= (:scope-id ok) (:scope-id (first @syncs)))))))

(deftest enter-reuses-an-existing-worktree
  (let [p      (port-with :sync-fn (constantly nil))
        first  (:ok (port/enter! p {:workspace *ws* :repo "alpha" :branch "b1"}))
        second (:ok (port/enter! p {:workspace *ws* :repo "alpha" :branch "b1"}))]
    (is (:created? first))
    (is (false? (:created? second)))
    (is (= (:path first) (:path second)))))

(deftest enter-honours-config-root-absolute-repo-and-existing-branch
  (let [root (str *ws* "/elsewhere")
        repo (str *ws* "/alpha")
        _    (git! repo "branch" "pre-existing")
        p    (adapter/make-port {:root-fn (constantly root) :sync-fn (constantly nil)})
        ok   (:ok (port/enter! p {:repo repo :branch "pre-existing" :sync? false}))]
    (is (= (str root "/alpha/pre-existing") (:path ok)))
    (is (not (contains? ok :sync)) "sync? false skips the index")))

(deftest refusals-are-typed-errors
  (let [p (port-with :sync-fn (constantly nil))]
    (is (= :worktree/not-a-repo
           (get-in (port/enter! p {:workspace *ws* :repo "nope" :branch "b"}) [:error :type])))
    (is (= :worktree/no-branch
           (get-in (port/enter! p {:workspace *ws* :repo "alpha" :branch ""}) [:error :type])))
    (is (= :worktree/not-found
           (get-in (port/leave! p {:workspace *ws* :repo "alpha" :branch "ghost"}) [:error :type])))
    (is (m/validate port/PortError (port/enter! p {:workspace *ws* :repo "nope" :branch "b"})))))

(deftest list-and-leave
  (let [[purges purge-fn] (recorder)
        p  (port-with :sync-fn (constantly nil) :purge-fn purge-fn)
        ok (:ok (port/enter! p {:workspace *ws* :repo "alpha" :branch "feat/y"}))]
    (testing "list by repo and by workspace"
      (is (= [(:path ok)] (mapv :path (:ok (port/list-worktrees p {:workspace *ws* :repo "alpha"})))))
      (is (= ["alpha@feat~y"] (mapv :scope-id (:ok (port/list-worktrees p {:workspace *ws*}))))))
    (testing "leave removes the worktree, deletes the merged branch, purges the scope"
      (let [res (port/leave! p {:workspace *ws* :repo "alpha" :branch "feat/y" :delete-branch? true})]
        (is (m/validate (port/result-schema port/LeaveInfo) res) (pr-str res))
        (is (:removed? (:ok res)))
        (is (:branch-deleted? (:ok res)))
        (is (not (.exists (io/file (:path ok)))))
        (is (= ["alpha@feat~y"] @purges))
        (is (= [] (:ok (port/list-worktrees p {:workspace *ws* :repo "alpha"}))))))))

(deftest leave-refuses-a-dirty-worktree-unless-discarded
  (let [p  (port-with :sync-fn (constantly nil) :purge-fn (constantly nil))
        ok (:ok (port/enter! p {:workspace *ws* :repo "alpha" :branch "dirty"}))]
    (spit (io/file (:path ok) "src" "alpha" "core.clj") "(ns alpha.core)\n(defn f [] 2)\n")
    (is (= :worktree/git-failed
           (get-in (port/leave! p {:workspace *ws* :repo "alpha" :branch "dirty"}) [:error :type])))
    (is (:removed? (:ok (port/leave! p {:workspace *ws* :repo "alpha" :branch "dirty" :discard? true}))))))

(deftest default-purge-refuses-a-non-worktree-scope
  (let [purge (get-in (adapter/make-port) [:ctx :purge-fn])]
    (is (contains? (purge "alpha") :refused))))

;; -----------------------------------------------------------------------------
;; The MCP surface over a STUB port: the handler speaks only the protocol.
;; -----------------------------------------------------------------------------

(defrecord StubPort [calls]
  port/IWorktreePort
  (enter! [_ req]
    (swap! calls conj [:enter req])
    {:ok {:path "/stub/wt" :branch (:branch req) :scope-id "stub@b" :parent-id "stub" :repo "/stub"}})
  (list-worktrees [_ req] (swap! calls conj [:list req]) {:ok []})
  (leave! [_ req]
    (swap! calls conj [:leave req])
    {:error {:type :worktree/not-found :message "nothing there"}}))

(defn- body [r] (json/read-str (:text r) :key-fn keyword))

(deftest the-carto-verbs-drive-the-port
  (let [calls (atom [])]
    (binding [handler/*port* (->StubPort calls)]
      (let [r (tools/handle-codebase-map {:command "worktree enter" :directory "/ws"
                                          :repo "r" :branch "b"})]
        (is (= "stub@b" (get-in (body r) [:result :scope-id])) (pr-str r)))
      (is (= [] (:result (body (tools/handle-codebase-map {:command "worktree-list" :workspace "/ws"})))))
      (let [r (tools/handle-codebase-map {:command "worktree_leave" :workspace "/ws" :repo "r" :branch "b"})]
        (is (str/includes? (str (:text r)) "nothing there"))))
    (is (= [:enter :list :leave] (mapv first @calls)))
    (is (= {:repo "r" :branch "b" :workspace "/ws"} (second (first @calls)))
        ":directory stands in for :workspace")))

(deftest default-port-resolves-the-git-adapter
  (is (satisfies? port/IWorktreePort (port/default-port)))
  (is (wt/worktree-scope-id? "alpha@feat~x")))
