;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.snippet-gc.idle
  "Which carto scopes still exist on disk but have not been used lately.

   `snippet-gc` calls a scope :dead when its worktree or directory is gone.
   That leaves the scopes whose checkout is still there and untouched for
   weeks. Their rows cost vector-store RAM and a scan rebuilds them, so they
   can be evicted.

     Collect   `candidates`: the rows of a plan the idle cut may judge
     Promote   `select`: those rows whose last activity is too old
     Boundary  `ScopeActivity`: git file times and scan-state stamps

   A scope whose activity cannot be read is never selected."
  (:require [clojure.string :as str]
            [malli.core :as m]
            [hive-spi.log.ports :as log]
            [hive-carto.cartography.worktree :as wt]))

;; =============================================================================
;; Schemas and port
;; =============================================================================

(def Candidate
  [:map
   [:scope-id :string]
   [:parent-id :string]
   [:branch :string]])

(def IdleRow
  [:map
   [:scope-id :string]
   [:parent-id :string]
   [:branch :string]
   [:verdict [:= :idle]]
   [:reason [:= :idle]]
   [:idle-ms nat-int?]])

(defprotocol IScopeActivity
  (last-active-ms [this row]
    "Epoch ms of the newest sign that the checkout behind the plan row `row`
     is in use, or nil when no sign can be read."))

;; =============================================================================
;; Selection (pure)
;; =============================================================================

(defn- path-row [scope-id]
  {:scope-id scope-id :parent-id scope-id :branch "" :verdict :live})

(defn candidates
  "The rows an idle cut may judge: every :live worktree scope of `plan`, and
   every absolute-path scope of `scope-ids` that `plan` did not call :dead.

   A scope that is the parent of a :live or :unknown worktree scope is left
   out: a worktree indexes only its delta and reads the rest through its
   parent. A plain project id is left out too. Pure."
  [scope-ids {:keys [dead live unknown]}]
  (let [parent? (into #{} (map :parent-id) (concat live unknown))
        dead?   (into #{} (map :scope-id) dead)]
    (into (into [] (remove (comp parent? :scope-id)) live)
          (comp (filter #(str/starts-with? % "/"))
                (remove wt/parse-scope-id)
                (remove dead?)
                (remove parent?)
                (map path-row))
          (sort (distinct scope-ids)))))

(defn- read-activity
  "`last-active-ms` of `row`, or nil when the port throws: a scope whose
   activity is unreadable is kept, and one bad scope must not end the pass."
  [activity row]
  (try (last-active-ms activity row)
       (catch Exception e
         (log/warn "carto/snippet-gc: activity unreadable, scope kept:"
                   (:scope-id row) (ex-message e))
         nil)))

(defn select
  "The `rows` whose last activity is at least `idle-ms` before `now-ms`, the
   longest idle first, each with :verdict :idle, :reason :idle and :idle-ms.
   A row is kept out when `activity` answers nil or throws."
  [rows activity now-ms idle-ms]
  (->> rows
       (keep (fn [row]
               (when-let [at (read-activity activity row)]
                 (let [age (- now-ms at)]
                   (when (>= age idle-ms)
                     (assoc row :verdict :idle :reason :idle :idle-ms age))))))
       (sort-by (juxt (comp - :idle-ms) :scope-id))
       vec))

(defn scan-active-ms
  "Newest epoch-ms `*-at` stamp of a scan-state row, or nil. Pure."
  [state]
  (when (map? state)
    (reduce (fn [newest [k v]]
              (if (and (integer? v) (keyword? k) (str/ends-with? (name k) "-at"))
                (max (or newest v) v)
                newest))
            nil state)))

;; =============================================================================
;; Boundary
;; =============================================================================

(defn- git-admin-dir
  "The git admin directory of the checkout that holds `dir`: `.git` itself in
   a main checkout, the directory its `.git` file names in a linked worktree.
   nil outside git."
  [dir]
  (loop [^java.io.File d (.getCanonicalFile (java.io.File. (str dir)))]
    (when d
      (let [g (java.io.File. d ".git")]
        (cond
          (.isDirectory g) g
          (.isFile g)      (wt/gitdir-of (.getPath d))
          :else            (recur (.getParentFile d)))))))

(defn checkout-active-ms
  "Newest change time of the git files that a commit, checkout, rebase or
   stage writes, for the checkout holding `dir`; nil outside git.

   `git status` can rewrite the index too, so a checkout something polls
   reads as active. An edit nothing staged is not seen."
  [dir]
  (when-let [^java.io.File admin (git-admin-dir dir)]
    (let [times (into [] (comp (map #(.lastModified (java.io.File. admin ^String %)))
                               (filter pos?))
                      ["index" "HEAD" "logs/HEAD"])]
      (when (seq times) (reduce max times)))))

(defn- newest
  "The largest of `times`, nils ignored, or nil."
  [times]
  (when-let [ts (seq (remove nil? times))] (reduce max ts)))

(defn scan-reader
  "`states`, a delay of the {scope-id state} rows remembered when a pass
   began -> fn of scope-id -> its newest scan stamp, this process's own row
   read at the call so that a scan started since counts, or nil."
  [states]
  (let [live (delay (requiring-resolve 'hive-carto.cartography.handlers.scan-state/scan-state))]
    (fn [scope-id]
      (newest [(scan-active-ms (get @states scope-id))
               (scan-active-ms (get @@@live scope-id))]))))

(defrecord ScopeActivity [dirs-of checkout-ms scan-ms]
  IScopeActivity
  (last-active-ms [_ row]
    (newest (cons (scan-ms (:scope-id row)) (map checkout-ms (dirs-of row))))))

(m/=> candidates [:=> [:cat [:sequential :string] :map] [:vector Candidate]])
(m/=> select [:=> [:cat [:sequential Candidate] :any :int :int] [:vector IdleRow]])
(m/=> scan-active-ms [:=> [:cat :any] [:maybe :int]])
(m/=> checkout-active-ms [:=> [:cat :any] [:maybe :int]])
