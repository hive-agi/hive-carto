;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.worktree-enter
  "The git-backed adapter of `hive-carto.worktree.port/IWorktreePort`:
   enter, list and leave a worktree of a repository nested in a multi-repo
   workspace root, which need not itself be a git repository.

   STRATIFICATION
     Domain   `resolve-repo-dir`, `worktree-path`, `info-row`. Pure over
              their inputs (paths and git answers).
     Collect  `git` runs one git command through the injected `:git-fn`.
     Effect   `enter*`, `list*`, `leave*` compose them; `:sync-fn` and
              `:purge-fn` reach the index and are injected, defaulting to the
              delta scan (`scan/scan-project!` on the worktree path, which
              routes to `scan-worktree-delta!`) and `purge/purge-scope!`.

   LOCATION. A worktree goes to `<root>/<repo-name>/<encoded branch>`. The
   root is, in order: the request's :worktrees-root, the
   `hive.carto.worktrees-root` system property, the CARTO_WORKTREES_ROOT
   environment variable, else `<dir above the main checkout>/.worktrees`,
   the main checkout being the parent of the repository's git COMMON dir.
   Nothing here reads the user's home."
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.string :as str]
            [hive-carto.cartography.config :as config]
            [hive-carto.cartography.worktree :as wt]
            [hive-carto.cartography.worktree.locate :as wt-locate]
            [hive-carto.worktree.port :as port]
            [malli.core :as m]
            [hive-carto.cartography.worktree.retired :as retired]
            [hive-carto.cartography.worktree.registry :as wt-registry]
            [hive-carto.cartography.worktree.archive :as archive]
            [hive-dsl.result :as r]))

;; =============================================================================
;; Collect: git
;; =============================================================================

(defn shell-git
  "Default `:git-fn`: (dir args) -> {:exit :out :err}."
  [dir args]
  (try (apply shell/sh "git" "-C" (str dir) args)
       (catch Throwable t {:exit -1 :out "" :err (.getMessage t)})))

(defn- git
  "Trimmed stdout on exit 0, else nil."
  [{:keys [git-fn]} dir & args]
  (let [{:keys [exit out]} (git-fn dir args)]
    (when (= 0 exit) (str/trim (str out)))))

(defn- git!
  "{:ok stdout} or {:error ...} naming the failing command."
  [{:keys [git-fn]} dir & args]
  (let [{:keys [exit out err]} (git-fn dir args)]
    (if (= 0 exit)
      {:ok (str/trim (str out))}
      {:error {:type    :worktree/git-failed
               :message (str "git " (str/join " " args) " in " dir ": "
                             (str/trim (str err out)))}})))

(defn- err [type message & {:as extra}]
  {:error (merge {:type type :message message} extra)})

;; =============================================================================
;; Domain
;; =============================================================================

(defn- canonical [p]
  (.getCanonicalPath (io/file (str p))))

(defn resolve-repo-dir
  "The directory `repo` names: itself when absolute, else `<workspace>/<repo>`.
   nil when neither can be formed. Pure."
  [workspace repo]
  (cond
    (str/blank? (str repo))               nil
    (.isAbsolute (io/file (str repo)))    (str repo)
    (not (str/blank? (str workspace)))    (str (io/file (str workspace) (str repo)))
    :else                                 nil))

(defn main-checkout
  "Root of the MAIN checkout of the repository containing `dir`: the parent
   of its git common dir. nil when `dir` is not in a git repository."
  [ctx dir]
  (when (.isDirectory (io/file (str dir)))
    (when-let [common (git ctx dir "rev-parse" "--path-format=absolute" "--git-common-dir")]
      (let [f (io/file common)]
        (when (= ".git" (.getName f))
          (canonical (.getParentFile f)))))))

(defn configured-root
  "Worktrees root from config: system property, then environment. nil when
   neither names one."
  []
  (some #(when-not (str/blank? %) %)
        [(System/getProperty "hive.carto.worktrees-root")
         (System/getenv "CARTO_WORKTREES_ROOT")]))

(defn worktree-path
  "Where the worktree of `main` on `branch` lives. Pure over `root-override`."
  [main branch root-override]
  (let [root (or root-override
                 (str (io/file (.getParent (io/file main)) ".worktrees")))]
    (str (io/file root (.getName (io/file main)) (wt/encode-branch branch)))))

(defn parent-id
  "The carto project id of the main checkout, or the repo directory name when
   no manifest declares one. Never a path: a scope id may not carry `/`."
  [{:keys [project-id-fn]} main]
  (let [pid (project-id-fn main)]
    (if (and (string? pid) (not (str/blank? pid)) (not (str/includes? pid "/")))
      pid
      (.getName (io/file main)))))

(defn info-row
  "A WorktreeInfo for the worktree at `path`."
  [ctx main path branch]
  (let [pid (parent-id ctx main)]
    {:path      path
     :branch    branch
     :base      (git ctx main "merge-base" "HEAD" branch)
     :scope-id  (wt/scope-id pid branch)
     :parent-id pid
     :repo      main}))

;; =============================================================================
;; Effect
;; =============================================================================

(defn- with-main
  "(f main) for the repo a request names, or the refusal."
  [ctx {:keys [workspace repo]} f]
  (if-let [dir (resolve-repo-dir workspace repo)]
    (if-let [main (main-checkout ctx dir)]
      (f main)
      (err :worktree/not-a-repo
           (str (pr-str repo) " resolves to " dir
                ", which is not inside a git repository")
           :dir dir))
    (err :worktree/no-repo "pass :repo (a name under :workspace, or an absolute path)")))

(defn- branch-exists? [ctx main branch]
  (some? (git ctx main "rev-parse" "--verify" "--quiet" (str "refs/heads/" branch))))

(defn enter*
  "IWorktreePort/enter! over `ctx`."
  [ctx {:keys [branch base worktrees-root sync?] :as req}]
  (if (str/blank? (str branch))
    (err :worktree/no-branch "pass :branch")
    (with-main ctx req
      (fn [main]
        (let [existing (wt-locate/locate-worktree main branch)
              path     (or existing
                           (worktree-path main branch
                                          (or worktrees-root ((:root-fn ctx)))))
              created  (when-not existing
                         (.mkdirs (.getParentFile (io/file path)))
                         (if (branch-exists? ctx main branch)
                           (git! ctx main "worktree" "add" path branch)
                           (git! ctx main "worktree" "add" "-b" branch path
                                 (or base "HEAD"))))]
          (if (:error created)
            created
            (let [path (canonical path)
                  row  (assoc (info-row ctx main path branch) :created? (nil? existing))]
              {:ok (if (false? sync?)
                     row
                     (assoc row :sync ((:sync-fn ctx) row)))})))))))

(defn- repo-dirs
  "Every git repository directly under `workspace` (a `.git` dir or file)."
  [workspace]
  (->> (.listFiles (io/file (str workspace)))
       (filter #(.exists (io/file % ".git")))
       (filter #(.isDirectory (io/file % ".git")))
       (map #(.getPath ^java.io.File %))
       sort))

(defn list*
  "IWorktreePort/list-worktrees over `ctx`."
  [ctx {:keys [workspace repo] :as req}]
  (let [rows (fn [main]
               (mapv (fn [{:keys [dir branch]}] (info-row ctx main (canonical dir) branch))
                     (sort-by :dir (wt/worktree-dirs-of main))))]
    (cond
      (not (str/blank? (str repo)))
      (with-main ctx req (fn [main] {:ok (rows main)}))

      (not (str/blank? (str workspace)))
      {:ok (into [] (mapcat (fn [d] (some-> (main-checkout ctx d) rows)))
                 (repo-dirs workspace))}

      :else (err :worktree/no-repo "pass :repo or :workspace"))))

(defn leave*
  "IWorktreePort/leave! over `ctx`."
  [ctx {:keys [branch delete-branch? discard? purge?] :as req}]
  (with-main ctx req
    (fn [main]
      (if-let [path (wt-locate/locate-worktree main branch)]
        (let [row     (info-row ctx main (canonical path) branch)
              removed (if discard?
                        (git! ctx main "worktree" "remove" "--force" path)
                        (git! ctx main "worktree" "remove" path))]
          (if (:error removed)
            removed
            (let [deleted (when delete-branch?
                            (git! ctx main "branch" (if discard? "-D" "-d") branch))]
              {:ok (cond-> {:path            (:path row)
                            :branch          branch
                            :scope-id        (:scope-id row)
                            :removed?        true
                            :branch-deleted? (boolean (:ok deleted))}
                     (:error deleted) (assoc :branch-error (get-in deleted [:error :message]))
                     (not (false? purge?)) (assoc :purged ((:purge-fn ctx) (:scope-id row))))})))
        (err :worktree/not-found
             (str "no worktree of " main " has " (pr-str branch) " checked out"))))))

;; =============================================================================
;; Port
;; =============================================================================

(defn- delta-sync
  "Index the worktree as the DELTA over its parent's index: `scan-project!`
   on the worktree path routes to `scan-worktree-delta!`."
  [{:keys [path]}]
  (try
    (let [scan! (requiring-resolve 'hive-carto.cartography.scan/scan-project!)
          rep   (scan! {:scope path})]
      (select-keys rep [:worktree :files :snippets :edges :errors :warnings]))
    (catch Throwable t
      {:error (str "delta sync failed: " (.getMessage t))})))

(defn- purge-scope
  "Drop a WORKTREE scope's carto rows. Refuses any id that is not one."
  [scope-id]
  (if (wt/worktree-scope-id? scope-id)
    (try
      (let [purge! (requiring-resolve 'hive-carto.cartography.purge/purge-scope!)]
        (:before (purge! scope-id :i-mean-it true)))
      (catch Throwable t {:error (.getMessage t)}))
    {:refused (str scope-id " is not a worktree scope")}))

(def ^:private no-candidates
  {:retire-candidates [] :retire-deferred [] :retire-renamed []})

(defn retire-candidates*
  "Collect + Promote, NO effect: which worktree scopes of the main checkout
   at `:main-dir` (project `:parent-id`) git says are gone, as a REPORT.
   Nothing is purged and no scan-state is cleared here; a sync calls this
   and only reports (`carto worktree-reap` is the one verb that acts).

   Every remembered worktree (`:scan-states-fn` -> [[key state] ...]) gets
   git's `retired/verdict` from the registry port `:registry`
   (`worktree.registry/IWorktreeRegistry`: `git worktree list --porcelain`
   and the admin entries `<main>/.git/worktrees/*`) and the `:dir-exists?`
   probe. A scope is a candidate only when git no longer lists its directory
   AND its admin entry is absent. A missing directory git still registers is
   DEFERRED; a directory git registers under another branch is RENAMED (a
   candidate to report, never purged by a sync).

   A registry that cannot answer decides nothing: every list comes back
   empty and the error is reported under `:error`. A blank `:main-dir` or
   `:parent-id`, or no scan-state seam, also decides nothing.

   Returns {:retire-candidates [row] :retire-deferred [row]
            :retire-renamed [row] (:error e)?}, row {:key :scope-id
   :worktree-dir}."
  [{:keys [scan-states-fn registry dir-exists? live-worktrees-fn]}
   {:keys [main-dir parent-id]}]
  (if (or (str/blank? (str main-dir)) (str/blank? (str parent-id))
          (nil? scan-states-fn) (nil? registry))
    no-candidates
    (let [main       (r/rescue (str main-dir) (canonical main-dir))
          listed     (wt-registry/registered-worktrees registry main)
          admin      (wt-registry/admin-worktree-dirs registry main)]
      (if-let [e (or (when (r/err? listed) listed) (when (r/err? admin) admin))]
        (assoc no-candidates :error (:error e))
        (let [rows       (r/rescue [] (vec (scan-states-fn)))
              ;; live = every branch GIT registers (wherever, or whether, its
              ;; directory is on disk), plus the on-disk dirs: an unmounted
              ;; worktree's branch stays live, so its scope is never retirable
              live       (let [registered (filter (fn [{:keys [path]}]
                                                    (and (string? path) (not= path main)))
                                                  (:ok listed))]
                           (when (every? (fn [{:keys [branch head]}]
                                           (or branch (and (string? head)
                                                           (re-matches #"[0-9a-f]{7,64}" head))))
                                         registered)
                             (into #{}
                                   (map (fn [{:keys [branch head]}]
                                          (wt/scope-id parent-id
                                                       (or branch (str "detached-" (subs head 0 (min 12 (count head))))))))
                                   registered)))
              candidates (keep (fn [[k state]]
                                 (when-let [w (retired/scan-state-worktree state)]
                                   (let [w   (-> w
                                                 (update :main-dir #(r/rescue % (canonical %)))
                                                 (update :worktree-dir #(r/rescue % (canonical %))))
                                         dir (:worktree-dir w)]
                                     {:key      k
                                      :worktree w
                                      :verdict  (retired/verdict
                                                 w (:ok listed)
                                                 (contains? (:ok admin) dir)
                                                 (r/rescue nil (boolean (dir-exists? dir))))})))
                               rows)
              {:keys [retirable deferred renamed]}
              (retired/retired-scopes {:parent-id      parent-id
                                       :main-dir       main
                                       :live-scope-ids live}
                                      candidates)]
          (if (nil? live)
            (assoc no-candidates :error :worktree/detached-head-unknown)
            {:retire-candidates retirable
             :retire-deferred   deferred
             :retire-renamed    renamed}))))))


(defn reap-retired*
  "`carto worktree-reap`: the explicit, copy-first purge of the worktree
   scopes `retire-candidates*` names as retirable. Dry-run unless
   `:i-mean-it` is exactly true.

   With `:i-mean-it true`, for each candidate scope, in order:
     1. `:archive-fn` copies the scope out (its rows, edges and scan-state)
        to an EDN archive (`worktree.archive/archive-scope!`), a Result;
     2. ONLY when that copy is ok, `:purge-fn` drops the scope's index and
        `:clear-state-fn` clears every scan-state key that named it.
   A scope whose copy fails is NOT purged and is reported under `:failed`.
   Deferred and renamed scopes are never purged; they are reported.

   The main checkout is the caller's: only candidates whose recorded
   `:main-dir` is canonical-equal to `:main-dir` are considered
   (`retired/retired-scopes`).

   Best-effort and non-throwing. Returns {:dry-run? bool
   :retire-candidates [...] :retire-deferred [...] :retire-renamed [...]
   :retired-scopes [scope-id] :cleared-states [key] :archives {scope-id
   path} :purged {scope-id summary} :failed {scope-id error} (:error e)?}."
  [{:keys [clear-state-fn purge-fn archive-fn scan-states-fn] :as ctx}
   {:keys [i-mean-it] :as request}]
  (let [report (retire-candidates* ctx request)
        base   (assoc report :dry-run? (not (true? i-mean-it))
                      :retired-scopes [] :cleared-states [] :archives {} :purged {} :failed {})]
    (if (or (not (true? i-mean-it)) (:error report) (nil? clear-state-fn) (nil? archive-fn))
      base
      (let [states  (into {} (r/rescue [] (vec (scan-states-fn))))
            by-scope (group-by :scope-id (:retire-candidates report))]
        (reduce
         (fn [acc [scope rows]]
           (let [keys*    (mapv :key rows)
                 archived (r/rescue (r/err :worktree/archive-failed {:scope scope})
                            (archive-fn scope {:scan-states (select-keys states keys*)
                                               :verdict     :retirable}))]
             (if (r/err? archived)
               (assoc-in acc [:failed scope] (:error archived))
               (let [purged  (r/rescue {:error :purge-failed} (purge-fn scope))
                     cleared (filterv #(r/rescue false (do (clear-state-fn %) true)) keys*)]
                 (-> acc
                     (update :retired-scopes conj scope)
                     (update :cleared-states into cleared)
                     (assoc-in [:archives scope] (get-in archived [:ok :file]))
                     (assoc-in [:purged scope] purged))))))
         base
         (sort-by key by-scope))))))

(defrecord GitWorktreePort [ctx]
  port/IWorktreePort
  (enter! [_ request] (enter* ctx request))
  (list-worktrees [_ request] (list* ctx request))
  (leave! [_ request] (leave* ctx request)))

(defn make-port
  "A GitWorktreePort. Every collaborator is injectable:
     :git-fn            (dir args) -> {:exit :out :err}
     :sync-fn           (WorktreeInfo) -> sync report
     :purge-fn          (scope-id) -> purge summary
     :project-id-fn     (dir) -> project-id | nil
     :root-fn           () -> worktrees root | nil
     :live-worktrees-fn (main-dir) -> [{:dir :branch} ...], for the retirement
     :dir-exists?       (dir) -> bool, for the retirement
     :registry          `worktree.registry/IWorktreeRegistry`, git's own
                        registry of the checkout's worktrees (default: the
                        git-backed registry over :git-fn)
     :archive-fn        (scope-id extra) -> Result {:file ...}, the copy
                        `reap-retired*` makes before any purge

   `retire-candidates*` and `reap-retired*` also read `:scan-states-fn` and
   `:clear-state-fn`, which have no default here: scan-state belongs to the
   handlers that own it."
  ([] (make-port {}))
  ([opts]
   (let [git-fn (or (:git-fn opts) shell-git)]
     (->GitWorktreePort
      (merge {:git-fn            git-fn
              :sync-fn           delta-sync
              :purge-fn          purge-scope
              :project-id-fn     config/canonical-project-id
              :root-fn           configured-root
              :live-worktrees-fn wt/worktree-dirs-of
              :dir-exists?       (fn [dir] (.isDirectory (io/file (str dir))))
              :registry          (wt-registry/git-registry git-fn)
              :archive-fn        archive/archive-scope!}
             opts)))))

(defn default-port
  "The port `hive-carto.worktree.port/default-port` resolves."
  []
  (make-port))

(defn retire-candidates!
  "`retire-candidates*` over `make-port`'s collaborators with `opts` merged
   on top. Reports only; purges nothing. `opts` carries the scan-state seam
   (`:scan-states-fn`); `request` is {:main-dir :parent-id}."
  [opts request]
  (retire-candidates* (merge (:ctx (make-port)) opts) request))

(defn reap-retired!
  "`reap-retired*` over `make-port`'s collaborators with `opts` merged on top.
   `opts` carries the scan-state seam (`:scan-states-fn`, `:clear-state-fn`),
   which only its owner can supply; `request` is {:main-dir :parent-id
   :i-mean-it}. Dry-run unless `:i-mean-it` is true."
  [opts request]
  (reap-retired* (merge (:ctx (make-port)) opts) request))

(m/=> resolve-repo-dir [:=> [:cat :any :any] [:maybe :string]])
(m/=> worktree-path [:=> [:cat :string :string [:maybe :string]] :string])
(m/=> enter* [:=> [:cat :map port/EnterRequest] (port/result-schema port/WorktreeInfo)])
(m/=> list* [:=> [:cat :map port/ListRequest] (port/result-schema [:vector port/WorktreeInfo])])
(m/=> leave* [:=> [:cat :map port/LeaveRequest] (port/result-schema port/LeaveInfo)])

(def ^:private RetireRow
  [:map [:key :any] [:scope-id :string] [:worktree-dir :string]])

(m/=> retire-candidates* [:=> [:cat :map [:map [:main-dir :any] [:parent-id :any]]]
                          [:map
                           [:retire-candidates [:vector RetireRow]]
                           [:retire-deferred [:vector RetireRow]]
                           [:retire-renamed [:vector RetireRow]]]])

(m/=> reap-retired* [:=> [:cat :map [:map [:main-dir :any] [:parent-id :any]]]
                       [:map
                        [:dry-run? :boolean]
                        [:retire-candidates [:vector RetireRow]]
                        [:retired-scopes [:vector :string]]
                        [:cleared-states [:vector :any]]
                        [:archives [:map-of :string [:maybe :string]]]
                        [:purged [:map-of :string :any]]
                        [:failed [:map-of :string :any]]]])
