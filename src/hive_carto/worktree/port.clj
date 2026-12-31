;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.worktree.port
  "The worktree PORT: enter, list and leave a git worktree of a repository
   NESTED in a multi-repo workspace, each worktree carrying its own carto
   scope derived from the parent project.

   This namespace is the whole contract a consumer (hive-git) needs and it
   requires nothing but malli, so a consumer can soft-resolve it without
   pulling the cartography graph:

       (when-let [port-fn (requiring-resolve 'hive-carto.worktree.port/default-port)]
         (enter! (port-fn) {:workspace ws :repo \"hive-carto\" :branch \"feat/x\"}))

   Every operation answers a Result-shaped map, `{:ok value}` or
   `{:error {:type kw :message str ...}}`, the shape hive-dsl.result uses,
   without depending on it."
  (:require [malli.core :as m]))

;; =============================================================================
;; Schemas
;; =============================================================================

(def EnterRequest
  "Where and what to enter.

     :workspace       a multi-repo workspace root (need not be a git repo)
     :repo            a repository name under :workspace, or an absolute path
     :branch          the branch the worktree checks out; created when absent
     :base            the ref a NEW branch starts from (default: the repo HEAD)
     :worktrees-root  directory worktrees are created under (default: from
                      config, else derived from the repo's git common dir)
     :sync?           index the worktree as a delta of its parent (default true)"
  [:map
   [:workspace {:optional true} [:maybe :string]]
   [:repo :string]
   [:branch :string]
   [:base {:optional true} [:maybe :string]]
   [:worktrees-root {:optional true} [:maybe :string]]
   [:sync? {:optional true} [:maybe :boolean]]])

(def WorktreeInfo
  "One worktree as the port reports it.

     :path       absolute worktree root
     :branch     branch checked out there
     :base       commit the branch forked from (merge-base with the repo HEAD)
     :scope-id   carto scope, `<parent-id>@<encoded branch>`
     :parent-id  the parent project's carto id
     :repo       absolute root of the main checkout
     :created?   true when this call created the worktree"
  [:map
   [:path :string]
   [:branch :string]
   [:base {:optional true} [:maybe :string]]
   [:scope-id :string]
   [:parent-id :string]
   [:repo :string]
   [:created? {:optional true} :boolean]
   [:sync {:optional true} :any]])

(def ListRequest
  "Which worktrees to list: one repo's, or every repo's under :workspace."
  [:map
   [:workspace {:optional true} [:maybe :string]]
   [:repo {:optional true} [:maybe :string]]])

(def LeaveRequest
  "Which worktree to remove.

     :delete-branch?  also delete the branch (only when merged, unless :discard?)
     :discard?        remove even with uncommitted changes
     :purge?          drop the worktree scope's carto rows (default true)"
  [:map
   [:workspace {:optional true} [:maybe :string]]
   [:repo :string]
   [:branch :string]
   [:delete-branch? {:optional true} [:maybe :boolean]]
   [:discard? {:optional true} [:maybe :boolean]]
   [:purge? {:optional true} [:maybe :boolean]]])

(def LeaveInfo
  [:map
   [:path :string]
   [:branch :string]
   [:scope-id :string]
   [:removed? :boolean]
   [:branch-deleted? :boolean]
   [:purged {:optional true} :any]])

(def PortError
  [:map [:error [:map [:type :keyword] [:message :string]]]])

(defn result-schema
  "Result-shaped schema over `ok-schema`."
  [ok-schema]
  [:or [:map [:ok ok-schema]] PortError])

;; =============================================================================
;; Protocol
;; =============================================================================

(defprotocol IWorktreePort
  (enter! [this request]
    "EnterRequest -> Result<WorktreeInfo>. Creates the worktree, or reuses
     the one already checked out on :branch.")
  (list-worktrees [this request]
    "ListRequest -> Result<[WorktreeInfo]>.")
  (leave! [this request]
    "LeaveRequest -> Result<LeaveInfo>."))

(def ^:private adapter-sym
  'hive-carto.cartography.worktree-enter/default-port)

(defn default-port
  "The git-backed adapter hive-carto ships, resolved at call time so this
   namespace stays dependency-free. nil when the adapter cannot load."
  []
  (try (some-> (requiring-resolve adapter-sym) (apply []))
       (catch Throwable _ nil)))

(m/=> result-schema [:=> [:cat :any] :any])
