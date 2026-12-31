;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.fixture
  "Reproducible fixture runs: fork a fixture repo at its baseline, let carto
   index and edit the fork, then put files AND index back.

   The run itself (git branch + worktree through yggdrasil) belongs to
   `hive-yggdrasil-storage.fixture`, resolved at call time so hive-carto
   carries no dependency on it. What carto owns is the INDEX: a run's scope
   is `<fixture>@fx-<run>`, the same id carto's worktree logic derives for
   the run's path, so a scan of the run lands there and nowhere else, and
   reset/close purge exactly that scope.

   Purging is refused for any scope the fixture registry did not mint, so
   these commands can never wipe a real project's index."
  (:require [clojure.string :as str]
            [hive-carto.cartography.handlers.common :refer [text-result error-result]]
            [hive-carto.cartography.handlers.scan-state :as sstate]
            [hive-carto.cartography.purge :as purge]))

(def ^:private fixture-ns 'hive-yggdrasil-storage.fixture)

(def ^:dynamic *fixture-api*
  "The fixture library as a map of sym -> fn, or nil to resolve
   `hive-yggdrasil-storage.fixture` at call time. The seam a test binds."
  nil)

(defn- fx-fn
  "The fixture library's `sym`, or nil when the library is not loaded."
  [sym]
  (if *fixture-api*
    (get *fixture-api* sym)
    (try (requiring-resolve (symbol (name fixture-ns) (name sym)))
         (catch Throwable _ nil))))

(def ^:private missing-library
  (str "hive-yggdrasil-storage is not on the classpath. Make it live with "
       "mcp__hive__hot command=\"inject\" path=\"<hive>/hive-yggdrasil-storage\"."))

(defn- public-run
  "A run as the wire sees it: no system handle."
  [run]
  (dissoc run :system))

(defn- fixture-scope?
  "True when `scope` is a run the fixture registry minted and still holds."
  [scope]
  (boolean (and (string? scope)
                (str/includes? scope "@fx-")
                (some-> (fx-fn 'lookup) (as-> f (f scope))))))

(defn- purge-index!
  "Wipe a run's carto rows and scan-state. Only ever called for a scope that
   `fixture-scope?` accepted."
  [scope]
  (let [p (purge/purge-scope! scope :i-mean-it true)]
    (sstate/clear-scan-state! scope)
    {:entries (get-in p [:before :carto-entries])
     :edges   (get-in p [:before :kg-edges])}))

(def ^:dynamic *purge-index*
  "(scope) -> summary. Holds the VAR so a redefinition is seen at call time;
   the seam a test binds instead of touching the live index."
  #'purge-index!)

(defn- with-run
  "Call (f run) for the open run at `:scope`, or answer the refusal."
  [op {:keys [scope]} f]
  (cond
    (nil? (fx-fn 'lookup))  (error-result missing-library)
    (not (fixture-scope? scope))
    (error-result (str op ": " (pr-str scope) " is not an open fixture run. "
                       "Runs are named <fixture>@fx-<run>; see fixture-list."))
    :else (f ((fx-fn 'lookup) scope))))

(defn handle-fixture-open
  "Fork a run of the fixture repo at `:directory` from its `:baseline` ref
   (default \"baseline\"). Answers the run's path and scope.

   A run is a linked worktree of the fixture, so carto indexes only its
   DELTA under the run's scope and reads every unchanged file through the
   fixture's own scope. Index the fixture once (`carto auto :directory
   <repo>`); after that `carto auto :directory <path>` covers the run, and
   reset/close purge only the run's own rows."
  [{:keys [directory baseline run-id fixture]}]
  (if-let [open! (fx-fn 'open!)]
    (if (str/blank? directory)
      (error-result "fixture-open: pass :directory, the fixture repo to fork")
      (let [run (open! (cond-> {:repo directory}
                         baseline (assoc :baseline baseline)
                         run-id   (assoc :run-id run-id)
                         fixture  (assoc :fixture fixture)))]
        (text-result (assoc (public-run run)
                            :command    "fixture-open"
                            :scope      (:project-id run)
                            :next-steps [(str "once per fixture: carto auto :directory " (:repo run))
                                         (str "per run, after edits: carto auto :directory " (:path run))]))))
    (error-result missing-library)))

(defn handle-fixture-drift
  "What the run at `:scope` changed since its baseline."
  [params]
  (with-run "fixture-drift" params
    (fn [run]
      (text-result (merge {:command "fixture-drift" :scope (:project-id run)}
                          ((fx-fn 'drift) run))))))

(defn handle-fixture-reset
  "Put the run at `:scope` back at its baseline: files re-forked, index
   purged. Re-index with `carto auto :directory <path>`."
  [params]
  (with-run "fixture-reset" params
    (fn [run]
      (let [purged (*purge-index* (:project-id run))]
        ((fx-fn 'reset!) run)
        (text-result {:command   "fixture-reset"
                      :scope     (:project-id run)
                      :path      (:path run)
                      :purged    purged
                      :drift     ((fx-fn 'drift) run)
                      :next-step (str "carto auto :directory " (:path run))})))))

(defn handle-fixture-close
  "Remove the run at `:scope`: branch and worktree dropped, index purged."
  [params]
  (with-run "fixture-close" params
    (fn [run]
      (text-result (assoc ((fx-fn 'close!) run {:reap-fn *purge-index*})
                          :command "fixture-close")))))

(defn handle-fixture-list
  "Every open fixture run."
  [_params]
  (if-let [open-runs (fx-fn 'open-runs)]
    (text-result {:command "fixture-list" :runs (open-runs)})
    (error-result missing-library)))
