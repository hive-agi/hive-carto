;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.worktree.file-mask
  "The per-FILE mask a worktree read applies to the parent rows it inherits.

   A worktree scope reads its own rows first and its parent's after
   (`scope/resolve-scope`, `entry-query/inherited-rows`). Deduping that
   fan-out per qn is not enough: a form the worktree DELETED from a file it
   changed has no worktree row to win the dedupe, so the parent's row answers
   for it, with main's body and main's line.

   The unit of truth is the file. When the worktree owns file F -- F is in its
   git delta (changed, added, deleted or untracked), or the worktree holds a
   row for F -- every parent row whose file is F (rebased) is hidden, whether
   the worktree still declares that form or not.

   STRATIFICATION
     Domain    `FileMask`, `own-row?`, `shadow-set`, `shadowed?`, `mask-rows`.
               Pure over values.
     Collect   `mask-for` reads the worktree a scope names and its delta (one
               git spawn, held `delta-ttl-ms`). nil for a scope that names no
               worktree. A delta git cannot answer is nil, and the mask then
               falls back to the files the worktree's own rows cover: an
               unknown delta never widens what is hidden.
     Boundary  `mask-scope-rows`, `shadowed-entry?`, `rebase-into-worktree`:
               the scope-addressed forms the read paths call."
  (:require [clojure.string :as str]
            [hive-carto.cartography.config :as config]
            [hive-carto.cartography.scan.tags :as tags]
            [hive-carto.cartography.worktree :as wt]
            [hive-dsl.result :as r]
            [malli.core :as m]))

;; =============================================================================
;; Domain (pure)
;; =============================================================================

(def FileMask
  "What a worktree read masks.

     :pid           the worktree's scope id; a row stored under it is its own
     :main-dir      the parent checkout's root
     :worktree-dir  the worktree's root
     :delta         worktree-relative paths git reports as differing from the
                    parent HEAD (deleted included), or nil when git could not
                    answer"
  [:map
   [:pid          :string]
   [:main-dir     :string]
   [:worktree-dir :string]
   [:delta        [:maybe [:set :string]]]])

(defn- with-slash [root]
  (if (str/ends-with? root "/") root (str root "/")))

(defn relative-path
  "`path` relative to `root`, or nil when it does not lie strictly under it.
   Pure."
  [root path]
  (when (and (string? root) (string? path) (not= root path) (wt/under? root path))
    (subs path (count (with-slash root)))))

(defn own-row?
  "True when `entry` is the worktree's own row: stored under its scope id, or
   (a row without `:project-id`) located under its root. Pure."
  [{:keys [pid worktree-dir]} entry]
  (let [owner (:project-id entry)]
    (if (some? owner)
      (= pid owner)
      (boolean (some->> (tags/entry-file-path entry) (wt/under? worktree-dir))))))

(defn shadow-set
  "The worktree-relative paths the worktree owns, for a read that answered
   `rows`: the git delta, plus the file of every own row among `rows`. Pure."
  [{:keys [delta worktree-dir] :as mask} rows]
  (into (or delta #{})
        (keep (fn [entry]
                (when (own-row? mask entry)
                  (relative-path worktree-dir (tags/entry-file-path entry)))))
        rows))

(defn shadowed?
  "True when `entry` is a PARENT row whose file the worktree owns (`shadow`,
   a `shadow-set`). A row without a file, or outside the parent root, is
   never shadowed. Pure."
  [mask shadow entry]
  (boolean
   (and (not (own-row? mask entry))
        (when-let [rel (relative-path (:main-dir mask) (tags/entry-file-path entry))]
          (contains? shadow rel)))))

(defn mask-rows
  "`rows` without the parent rows the worktree's files shadow. A nil `mask`
   (no worktree) answers `rows` untouched. Metadata on `rows` is preserved.
   Pure."
  [mask rows]
  (if (or (nil? mask) (empty? rows))
    rows
    (let [shadow (shadow-set mask rows)]
      (if (empty? shadow)
        rows
        (with-meta (into [] (remove #(shadowed? mask shadow %)) rows)
          (meta rows))))))

(defn edge-shadow-set
  "The worktree-relative paths the worktree owns, for an edge read that
   answered `rows` (maps with an absolute `:file`, no tags): the git delta,
   plus the file of every row located in the worktree. Pure."
  [{:keys [delta worktree-dir]} rows]
  (into (or delta #{})
        (keep #(relative-path worktree-dir (some-> (:file %) str)))
        rows))

(defn edge-shadowed?
  "True when edge `row` is located (`:file`) in the parent checkout, in a file
   the worktree owns (`shadow`, an `edge-shadow-set`). A row without a file,
   inside the worktree, or outside the parent root is never shadowed. Pure."
  [{:keys [main-dir worktree-dir]} shadow row]
  (boolean
   (when-let [f (some-> (:file row) str)]
     (and (not (wt/under? worktree-dir f))
          (when-let [rel (relative-path main-dir f)]
            (contains? shadow rel))))))

(defn mask-edge-rows
  "Edge `rows` without those located in parent files the worktree owns. A nil
   `mask` (no worktree) answers `rows` untouched. Metadata on `rows` is
   preserved. Pure."
  [mask rows]
  (if (or (nil? mask) (empty? rows))
    rows
    (let [shadow (edge-shadow-set mask rows)]
      (if (empty? shadow)
        rows
        (with-meta (into [] (remove #(edge-shadowed? mask shadow %)) rows)
          (meta rows))))))

;; =============================================================================
;; Collect
;; =============================================================================

(def delta-ttl-ms
  "Longest a worktree's git delta answers without being recomputed."
  2000)

(defonce ^:private delta-cache (atom {}))

(defn clear-delta-cache!
  "Forget every cached delta. Returns nil."
  []
  (reset! delta-cache {})
  nil)

(defn cached-delta
  "`worktree/git-delta` for the pair, held `delta-ttl-ms`. A nil answer (git
   could not compute) is never cached."
  [main-dir worktree-dir]
  (let [k      [main-dir worktree-dir]
        now    (System/currentTimeMillis)
        cached (get @delta-cache k)]
    (if (and cached (< (- now (long (:at cached))) (long delta-ttl-ms)))
      (:delta cached)
      (let [delta (wt/git-delta main-dir worktree-dir)]
        (when delta
          (swap! delta-cache (fn [c] (assoc (if (> (count c) 64) {} c)
                                            k {:at now :delta delta}))))
        delta))))

(defn- worktree-like-scope?
  "True when `scope` can name a worktree: a worktree scope id or a path."
  [scope]
  (and (string? scope) (not (str/blank? scope))
       (or (wt/worktree-scope-id? scope) (str/includes? scope "/"))))

(defn mask-for
  "The `FileMask` of the worktree `scope` names (scope id or a path inside
   it), or nil when it names none.

   opts (injectable): `:worktree-fn` scope -> WorktreeScope | nil (default
   `config/worktree-of-scope`), `:delta-fn` (main wt) -> Delta | nil (default
   `cached-delta`), `:canonical-fn` scope -> project-id (unused; kept for
   callers that still pass it). Never throws."
  ([scope] (mask-for scope nil))
  ([scope {:keys [worktree-fn delta-fn]
           :or   {worktree-fn  config/worktree-of-scope
                  delta-fn     cached-delta}}]
   (r/rescue nil
     (when (worktree-like-scope? scope)
       (when-let [{:keys [scope-id main-dir worktree-dir]} (worktree-fn scope)]
         {:pid          scope-id
          :main-dir     main-dir
          :worktree-dir worktree-dir
          :delta        (when-let [{:keys [changed untracked]} (delta-fn main-dir worktree-dir)]
                          (into (set changed) untracked))})))))

;; =============================================================================
;; Boundary
;; =============================================================================

(defn mask-scope-rows
  "`rows` answered for `scope`, minus the parent rows its worktree's files
   shadow. `rows` untouched for a scope that names no worktree."
  [scope rows]
  (if (or (empty? rows) (not (worktree-like-scope? scope)))
    rows
    (mask-rows (mask-for scope) rows)))

(defn mask-scope-edge-rows
  "Edge `rows` answered for `scope`, minus those located in parent files its
   worktree owns. `rows` untouched for a scope that names no worktree."
  [scope rows]
  (if (or (empty? rows) (not (worktree-like-scope? scope)))
    rows
    (mask-edge-rows (mask-for scope) rows)))

(defn mask-scope-result
  "A vector-store answer for `scope` (a seq of entries or a `{:results [...]}`
   envelope) minus the parent rows its worktree's files shadow. A row that is
   not a map (an opaque backend point) is kept, as is anything that is not a
   row set (an error map, nil). Row order is preserved."
  [scope res]
  (let [mask-seq (fn [rows]
                   (let [maps (filterv map? rows)
                         kept (set (mask-scope-rows scope maps))]
                     (if (= (count kept) (count (set maps)))
                       (vec rows)
                       (filterv #(or (not (map? %)) (contains? kept %)) rows))))]
    (cond
      (sequential? res)
      (mask-seq res)

      (and (map? res) (sequential? (:results res)))
      (update res :results mask-seq)

      :else res)))

(defn shadowed-entry?
  "True when `entry`, answered for `scope`, is a parent row for a file the
   worktree `scope` names has in its git delta. False when the scope names no
   worktree or git cannot report the delta."
  [scope entry]
  (boolean
   (when (worktree-like-scope? scope)
     (when-let [mask (mask-for scope)]
       (shadowed? mask (or (:delta mask) #{}) entry)))))

(defn rebase-into-worktree
  "`config/rebase-into-worktree`, except that a file in the worktree's delta
   is never moved: the parent's row describes main's copy, and pairing its
   line with the worktree's different copy names the wrong form."
  [scope file]
  (let [mask (when (worktree-like-scope? scope) (mask-for scope))
        rel  (when mask (relative-path (:main-dir mask) file))]
    (if (and rel (contains? (or (:delta mask) #{}) rel))
      file
      (config/rebase-into-worktree scope file))))

;; =============================================================================
;; Contracts (malli)
;; =============================================================================

(m/=> relative-path [:=> [:cat :any :any] [:maybe :string]])
(m/=> own-row? [:=> [:cat FileMask :map] :boolean])
(m/=> shadow-set [:=> [:cat FileMask [:sequential :map]] [:set :string]])
(m/=> shadowed? [:=> [:cat FileMask [:set :string] :map] :boolean])
(m/=> mask-for [:=> [:cat :any [:? [:maybe :map]]] [:maybe FileMask]])
