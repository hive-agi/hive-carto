;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.worktree.retired
  "Which worktree scopes of a main checkout are RETIRED: their checkout was
   removed outside carto (`git worktree remove`, a deleted directory), so no
   `leave!` ever purged their index, yet scan-state still remembers them.

   A worktree indexed as a delta keeps its own rows under `<parent>@<branch>`
   and its own scan-state row. `worktree-enter/leave*` drops both when carto
   removes the worktree; a removal carto never saw left both behind for good
   (an earlier bug report, CARTO-WT-REAP-DEAD). Scan-state is the
   registry that still names those scopes: a finished delta scan records the
   WorktreeScope it ran on, directory included.

   STRATIFICATION
     Domain   `scan-state-worktree`, `verdict`, `retired-scopes`. Pure: the
              caller collects scan-state rows, git's worktree registry
              (`worktree.registry`), the admin-entry and disk probes, and
              performs whatever follows (`worktree-enter/retire-candidates*`
              reports; only `carto worktree-reap` purges).

   The decision is conservative by construction. A row is retirable only on
   git's MEASUREMENT: it recorded a worktree of this very checkout, git no
   longer lists that directory and its admin entry is absent, and no live
   worktree carries the scope. A directory that is merely missing while git
   still registers it is DEFERRED. Anything unknown stays."
  (:require [hive-carto.cartography.worktree :as wt]
            [malli.core :as m]))

(defn scan-state-worktree
  "The worktree a scan-state row RECORDS: the WorktreeScope its delta scan
   reported (`scan/scan-worktree-delta!` puts it under the report's
   `:worktree`, and a finalized scan-state keeps the report as `:result`),
   or, failing that, the one the scan recorded on the row when it STARTED
   (`handlers.scan-run/record-worktree!*`, under the row's own `:worktree`),
   so a delta scan that never finished still leaves its proof.
   nil when the row records none: a plain scope, a scan of a worktree that
   recorded nothing, or a `:scope-id` that is not a worktree scope id. Pure."
  [state]
  (let [valid? (fn [w]
                 (and (map? w)
                      (string? (:scope-id w))
                      (string? (:worktree-dir w))
                      (wt/worktree-scope-id? (:scope-id w))))
        w      (some #(when (valid? %) %)
                     [(get-in state [:result :worktree]) (get state :worktree)])]
    (when w
      (select-keys w [:parent-id :scope-id :branch :main-dir :worktree-dir]))))

(def Verdict
  "The CLOSED set of answers git's registry gives about one recorded
   worktree scope:
     :retirable  its admin entry is ABSENT: git pruned it, the checkout is
                 gone for git too;
     :deferred   its directory is missing but git still registers it
                 (admin entry present, prunable or locked): UNKNOWN, kept;
     :renamed    git registers the same directory under a DIFFERENT branch:
                 the recorded scope id is stale (a candidate, never purged
                 by a sync);
     :live       git registers it on its recorded branch and it is on disk;
     :unknown    git's registry could not be read: nothing is decided."
  [:enum :retirable :deferred :renamed :live :unknown])

(defn verdict
  "Pure: the Verdict for one recorded worktree, given git's registry.

   `registered` is git's answer for the main checkout as a seq of
   RegisteredWorktree (`worktree.registry`), or nil when git could not
   answer. `admin?` is whether `<main>/.git/worktrees/<name>` exists (true,
   false, or nil for unknown). `exists?` is whether the recorded directory is
   on disk (true, false, nil unknown).

   Only git's MEASUREMENT retires: an absent admin entry for a directory git
   no longer lists. A missing directory alone never does."
  [{:keys [worktree-dir branch]} registered admin? exists?]
  (if (nil? registered)
    :unknown
    (let [row (some #(when (= (:path %) worktree-dir) %) registered)]
      (cond
        (and (nil? row) (false? admin?))                      :retirable
        (and row (some? (:branch row)) (some? branch)
             (not= (:branch row) branch))                     :renamed
        (and row (true? exists?))                             :live
        :else                                                 :deferred))))

(defn retired-scopes
  "The worktree scopes of ONE main checkout that scan-state still remembers,
   sorted by git's verdict. Pure.

   `candidates` are `{:key :worktree :verdict}` rows: the scan-state key, the
   worktree that row recorded (`scan-state-worktree`), and its `verdict`. A
   candidate counts only when it was a worktree of THIS checkout: its
   recorded `:parent-id` and `:main-dir` are `parent-id` and `main-dir`, and
   its scope id parses to that parent. A clone of the same project elsewhere
   has worktrees this checkout cannot see, and they are not its to judge.
   No live worktree of the checkout may carry the scope id (`live-scope-ids`),
   so a branch checked out again elsewhere keeps its index.

   Returns {:retirable [row] :deferred [row] :renamed [row]}, each row
   `{:key :scope-id :worktree-dir}`, sorted by key. `:live` and `:unknown`
   candidates appear nowhere: nothing is decided about them."
  [{:keys [parent-id main-dir live-scope-ids]} candidates]
  (let [live  (set live-scope-ids)
        ours? (fn [{:keys [worktree]}]
                (and (map? worktree)
                     (= parent-id (:parent-id worktree))
                     (= parent-id (wt/parent-of (:scope-id worktree)))
                     (= main-dir (:main-dir worktree))))
        row   (fn [{:keys [key worktree]}]
                {:key          key
                 :scope-id     (:scope-id worktree)
                 :worktree-dir (:worktree-dir worktree)})
        pick  (fn [v]
                (->> candidates
                     (filter #(and (ours? %) (= v (:verdict %))))
                     (remove #(and (= :retirable v)
                                   (contains? live (get-in % [:worktree :scope-id]))))
                     (map row)
                     (sort-by (comp str :key))
                     vec))]
    {:retirable (pick :retirable)
     :deferred  (pick :deferred)
     :renamed   (pick :renamed)}))

;; =============================================================================
;; Contracts (malli)
;; =============================================================================

(m/=> scan-state-worktree [:=> [:cat :any] [:maybe :map]])
(m/=> verdict [:=> [:cat :map [:maybe [:sequential :map]] [:maybe :boolean] [:maybe :boolean]] Verdict])
(m/=> retired-scopes [:=> [:cat :map [:sequential :map]]
                      [:map [:retirable [:vector :map]] [:deferred [:vector :map]] [:renamed [:vector :map]]]])
