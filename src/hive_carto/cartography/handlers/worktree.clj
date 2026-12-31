;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.worktree
  "`carto worktree enter|list|leave`: the MCP face of
   `hive-carto.worktree.port/IWorktreePort`."
  (:require [hive-carto.cartography.handlers.common :refer [text-result error-result]]
            [hive-carto.cartography.worktree-enter :as adapter]
            [hive-carto.worktree.port :as port]))

(def ^:dynamic *port*
  "The IWorktreePort the handlers drive, or nil for the git adapter. The seam
   a test binds a stub port into."
  nil)

(defn- the-port [] (or *port* (adapter/default-port)))

(defn- request
  "Wire params -> port request. `:directory` stands in for :workspace, so a
   caller already holding the workspace root as a directory can pass it."
  [{:keys [workspace directory repo branch base worktrees-root
           sync? delete-branch? discard? purge?]}]
  (cond-> {:repo (str repo) :branch (str branch)}
    (or workspace directory)  (assoc :workspace (or workspace directory))
    base                      (assoc :base base)
    worktrees-root            (assoc :worktrees-root worktrees-root)
    (some? sync?)             (assoc :sync? sync?)
    (some? delete-branch?)    (assoc :delete-branch? delete-branch?)
    (some? discard?)          (assoc :discard? discard?)
    (some? purge?)            (assoc :purge? purge?)))

(defn- answer [command result]
  (if-let [e (:error result)]
    (error-result (str command ": " (:message e)))
    (text-result {:command command :result (:ok result)})))

(defn handle-worktree-enter
  "Create or reuse the worktree of :repo on :branch; answer its path, branch,
   base and carto scope, delta-synced from the parent index."
  [params]
  (answer "worktree-enter" (port/enter! (the-port) (request params))))

(defn handle-worktree-list
  "Every worktree of :repo, or of every repo under :workspace."
  [{:keys [workspace directory repo]}]
  (answer "worktree-list"
          (port/list-worktrees (the-port) (cond-> {}
                                            (or workspace directory) (assoc :workspace (or workspace directory))
                                            repo (assoc :repo repo)))))

(defn handle-worktree-leave
  "Remove the worktree of :repo on :branch and purge its carto scope."
  [params]
  (answer "worktree-leave" (port/leave! (the-port) (request params))))

(defn handle-worktree-reap
  "Purge, copy-first and only with :i-mean-it true, the worktree scopes of
   the main checkout :scope that git says are gone; dry-run by default.
   See `handlers.sync/worktree-reap*`."
  [params]
  (let [reap* (requiring-resolve 'hive-carto.cartography.handlers.sync/worktree-reap*)]
    (text-result (assoc (reap* {} {:scope     (:scope params)
                                   :i-mean-it (true? (or (:i-mean-it params) (:i_mean_it params)))})
                        :command "worktree-reap"))))
