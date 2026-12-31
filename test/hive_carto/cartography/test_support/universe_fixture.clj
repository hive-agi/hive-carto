;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.test-support.universe-fixture
  "The CARTO-SCAN-UNIVERSE fixture: the shape
   the card measured on hive-carto itself. A main checkout whose `.claude/` is
   excluded through `.git/info/exclude`, with one LIVE linked worktree at
   `.claude/worktrees/live` and the remains of a REMOVED one at
   `.claude/worktrees/gone` (rows and scan-state, no checkout). The parent's
   index holds rows for a file of each, as a pre-fix parent scan left them;
   each worktree scope holds its own delta rows; scan-state remembers both
   worktrees, the removed one under its path AND its scope id.

   Every store is reached through the host ports a real JVM uses
   (`runtime.ports`: `:memory/store` for snippet and hash rows, the
   `:kg/slot-*` capabilities for edges and scan-state), so production code
   runs unmodified. The one stand-in is the parent's root, primed into the
   project-dir cache: it is what the host's project tree answers in
   production, and the test JVM has no host tree.

   Install with `(use-fixtures :each with-universe-fixture)`; the running test
   reads the fixture through `*fx*`."
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [hive-spi.memory.ports :as mem]
            [hive-spi.memory.stub :as stub]
            [hive-carto.runtime.ports :as ports]
            [hive-carto.cartography.test-support.mem-slot :as mem-slot]
            [hive-carto.cartography.scope :as scope]
            [hive-carto.cartography.scan :as scan]
            [hive-carto.cartography.scan.tags :as tags]
            [hive-carto.cartography.worktree :as wt]
            [hive-carto.cartography.handlers.scan-state :as sstate]
            [hive-carto.cartography.handlers.scan-run :as scan-run]
            [hive-carto.cartography.scan.digest :as digest]))

(def ^:dynamic *fx*
  "The fixture of the running test, bound by `with-universe-fixture`."
  nil)

;; =============================================================================
;; The tree: a main checkout, a live worktree, the path of a removed one
;; =============================================================================

(defn- spit-file! [f content]
  (io/make-parents f)
  (spit f content))

(defn- delete-tree! [^java.io.File f]
  (when (.isDirectory f) (run! delete-tree! (.listFiles f)))
  (.delete f))

(defn- temp-root! ^java.io.File []
  (.getCanonicalFile
   (.toFile (java.nio.file.Files/createTempDirectory
             "carto-universe" (make-array java.nio.file.attribute.FileAttribute 0)))))

(defn- linked-worktree!
  "The on-disk shape `git worktree add` leaves for `branch` at
   `<root>/.claude/worktrees/<name>`, written directly so no git process runs:
   the worktree's `.git` FILE, its admin dir under the main `.git/worktrees`,
   and the tracked manifest every checkout of the project carries."
  [^java.io.File root name branch pid]
  (let [wt-dir (io/file root ".claude" "worktrees" name)
        admin  (io/file root ".git" "worktrees" name)]
    (spit-file! (io/file admin "commondir") "../..\n")
    (spit-file! (io/file admin "HEAD") (str "ref: refs/heads/" branch "\n"))
    (spit-file! (io/file admin "gitdir") (str (.getPath (io/file wt-dir ".git")) "\n"))
    (spit-file! (io/file wt-dir ".git") (str "gitdir: " (.getPath admin) "\n"))
    (spit-file! (io/file wt-dir ".hive-project.edn") (pr-str {:project-id pid}))
    (.getCanonicalPath wt-dir)))

(defn- universe-tree!
  "A real git repository with `.claude/` excluded, the parent's own source
   file, a live linked worktree holding its copy of that file, and the path
   a removed worktree's file used to live at."
  []
  (let [root (temp-root!)
        pid  (str "universe-" (subs (str (java.util.UUID/randomUUID)) 0 8))
        own  (io/file root "src" "demo" "core.clj")
        app  (io/file root "src" "demo" "app.clj")]
    (shell/sh "git" "init" "-q" (.getPath root))
    (spit-file! (io/file root ".hive-project.edn") (pr-str {:project-id pid}))
    (spit-file! (io/file root ".git" "info" "exclude") ".claude/\n")
    (spit-file! own "(ns demo.core)\n\n(defn greet [x] x)\n")
    (spit-file! app "(ns demo.app (:require [demo.core :as c]))\n\n(defn main [] (c/greet 1))\n")
    (let [live (linked-worktree! root "live" "feat/live" pid)
          gone (io/file root ".claude" "worktrees" "gone")]
      (spit-file! (io/file live "src" "demo" "core.clj")
                  "(ns demo.core)\n\n(defn greet [x] (str x))\n\n(defn shout [x] (str x \"!\"))\n")
      {:root       (.getPath root)
       :pid        pid
       :app        (.getPath app)
       :own        (.getPath own)
       :live       live
       :live-scope (wt/scope-id pid "feat/live")
       :nested     (str live "/src/demo/core.clj")
       :gone       (.getPath gone)
       :gone-scope (wt/scope-id pid "feat/gone")
       :removed    (.getPath (io/file gone "src" "demo" "gone.clj"))})))

;; =============================================================================
;; The stores: index rows, edges, scan-state
;; =============================================================================

(defn row-id
  "The id production mints for the snippet row of `qn` in scope `pid`
   (`scan.digest/generate-entry-id`). Two files of one scope declaring the
   same qn mint the same id, which is the collision the fixture seeds."
  [qn pid]
  (digest/generate-entry-id qn pid))

(defn snippet [id pid file qn]
  {:id         id
   :type       "snippet"
   :project-id pid
   :content    (str "(defn " (name (symbol qn)) ")")
   :tags       [tags/carto-tag (str "qn:" qn) (tags/file-path-tag file)
                (str "ns:" (namespace (symbol qn)))]})

(defn hash-row [id pid file sha]
  {:id         id
   :type       "snippet"
   :project-id pid
   :content    sha
   :tags       [tags/carto-tag tags/perfile-hash-tag (tags/file-path-tag file)
                (tags/sha-tag sha)]})

(defn- seed-index!
  "The rows a pre-fix parent scan and the two worktrees' delta scans left,
   under PRODUCTION ids (`digest/generate-entry-id` over qn and scope):

     - the parent's `demo.core/greet`: its own file AND its nested copy
       under the live worktree declare it, so both mint the SAME id and the
       store keeps ONE row, whose `file:` tag names the nested copy (the
       write that landed last). This collision is the shape the card measured
       and the one a reap must never turn into a missing qn;
     - the parent's `demo.app/main`, a caller of greet in an owned file;
     - the parent's copy of the removed worktree's `demo.gone/bye`;
     - each worktree scope's own delta rows."
  [store {:keys [pid own app nested removed live-scope gone-scope]}]
  (let [sha #(or (scan/file-content-hash %) "absent")]
    (doseq [entry [(snippet (row-id "demo.core/greet" pid) pid own "demo.core/greet")
                   (hash-row "own-hash" pid own (sha own))
                   (snippet (row-id "demo.app/main" pid) pid app "demo.app/main")
                   (hash-row "app-hash" pid app (sha app))
                   ;; the nested copy re-mints the parent's greet id: one row, nested tag
                   (snippet (row-id "demo.core/greet" pid) pid nested "demo.core/greet")
                   (hash-row "nested-hash" pid nested (sha nested))
                   ;; ...and its copy of demo.core/shout, which no owned file declares
                   (snippet (row-id "demo.core/shout" pid) pid nested "demo.core/shout")
                   (snippet (row-id "demo.gone/bye" pid) pid removed "demo.gone/bye")
                   (hash-row "removed-hash" pid removed "absent")
                   (snippet (row-id "demo.core/greet" live-scope) live-scope nested "demo.core/greet")
                   (snippet (row-id "demo.core/shout" live-scope) live-scope nested "demo.core/shout")
                   (hash-row "live-hash" live-scope nested (sha nested))
                   (snippet (row-id "demo.gone/bye" gone-scope) gone-scope removed "demo.gone/bye")
                   (hash-row "gone-hash" gone-scope removed "absent")]]
      (mem/add-entry! store entry))))

(defn edge [id from to scope]
  {:kg-edge/id            id
   :kg-edge/from          from
   :kg-edge/to            to
   :kg-edge/relation      :calls
   :kg-edge/scope         scope
   :kg-edge/created-by    "cartography"
   :kg-edge/source-type   :clj-kondo
   :kg-edge/last-verified (java.util.Date.)})

(defn- seed-edges!
  "Edges on production ids: the parent's own `main -> greet` call (greet's
   one row carries the NESTED file tag, see `seed-index!`), the removed
   worktree's copy calling greet, and the removed scope's own edge."
  [kg {:keys [pid gone-scope]}]
  (let [greet (row-id "demo.core/greet" pid)
        main  (row-id "demo.app/main" pid)
        bye   (row-id "demo.gone/bye" pid)
        gone  (row-id "demo.gone/bye" gone-scope)]
    (mem-slot/transact! kg [(edge "e-main->greet" main greet pid)
                            (edge "e-removed->greet" bye greet pid)
                            (edge "e-main->main" main main pid)
                            (edge "e-gone" gone gone gone-scope)])))

(defn- worktree-report
  "The report a finished delta scan of a worktree leaves as its scan-state
   `:result`."
  [pid root wt-dir branch]
  {:snippets 1 :edges 0 :errors [] :warnings []
   :worktree {:parent-id    pid
              :scope-id     (wt/scope-id pid branch)
              :branch       branch
              :main-dir     root
              :worktree-dir wt-dir
              :strategy     :delta}})

(defn- seed-scan-states!
  "Scan-state through the production finalizer: the live worktree scanned by
   path, the removed one scanned by path AND by scope id."
  [{:keys [pid root live gone gone-scope]}]
  (let [finalize! (partial scan-run/finalize-scope!*
                           {:persist-and-stamp!  sstate/persist-and-stamp!
                            :emit-scan-finished! (fn [& _] nil)})]
    (finalize! live {:result (worktree-report pid root live "feat/live")})
    (finalize! gone {:result (worktree-report pid root gone "feat/gone")})
    (finalize! gone-scope {:result (worktree-report pid root gone "feat/gone")})))

(defn with-universe-fixture
  "Run `f` with `*fx*` bound to a fresh fixture and its stores installed as
   the host ports."
  [f]
  (let [kg    (mem-slot/create!)
        store (stub/create-store)
        fx    (assoc (universe-tree!) :store store :kg kg)]
    (try
      (ports/with-ports (merge (ports/snapshot)
                               (mem-slot/port-map kg)
                               {:memory/store (fn [_slot] store)})
        (scope/clear-project-dir-cache!)
        (scope/cached-project-dir (:pid fx) (constantly (:root fx)))
        (seed-index! store fx)
        (seed-edges! kg fx)
        (seed-scan-states! fx)
        (binding [*fx* fx] (f)))
      (finally
        (swap! sstate/scan-state dissoc (:live fx) (:gone fx) (:gone-scope fx))
        (scope/clear-project-dir-cache!)
        (mem-slot/destroy! kg)
        (delete-tree! (io/file (:root fx)))))))

;; =============================================================================
;; Observations over the stores
;; =============================================================================

(defn index-ids
  "The ids of every row the snippet store still holds."
  [store]
  (set (map :id (mem/query-entries store {:limit 1000}))))

(defn add-edges!
  "Transact `edges` (built with `edge`) into the fixture's KG slot store."
  [kg edges]
  (mem-slot/transact! kg edges))

(defn edge-ids
  "The ids of every edge the KG slot still holds."
  [kg]
  (set (map first (mem-slot/q kg '[:find ?id :where [_ :kg-edge/id ?id]]))))

(defn persisted-state-keys
  "Every key the persisted scan-state mirror still holds."
  [kg]
  (set (map first (mem-slot/q kg '[:find ?pid :where [_ :carto.scan-state/project-id ?pid]]))))

(defn relative
  "`path` relative to the running fixture's root, so a golden never holds
   the temp directory."
  [path]
  (subs (str path) (inc (count (:root *fx*)))))

(def sync-deps
  "The sync's own collaborators; the stores come through the ports."
  {:emit-fin                 (fn [_ _] nil)
   :reconcile-changed-files! (fn [& _] {})})
