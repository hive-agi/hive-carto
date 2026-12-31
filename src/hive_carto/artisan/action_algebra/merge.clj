;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.merge
  "Action Algebra — structural 3-way merge PREVIEW of two ActionLog branch
   tips (CARTO-RBT-A0).

   Refactor-as-branch rides the ActionLog DAG (memory: an earlier design decision). This namespace is the READ-ONLY half: given two
   branch tips it computes their merge WITHOUT touching the filesystem, the
   store, or the schema —

     1. find the merge-base (deepest common ancestor) via `log/merge-base`;
     2. fold each side's forward `:commit/patch`es (the commits applied after
        the base, OLDEST-first = apply order) into one CartoPatch;
     3. compose the two sides via the patch-algebra's conflict-aware
        `compose/merge-patches`.

   Because edits are TYPED CartoPatch ops keyed on `[file qn ns]` anchors, the
   merge is structural, not textual: disjoint resources auto-merge and same-qn
   collisions surface as typed conflict records. This is 'natural merge by
   construction' (memory: an earlier design decision).

   PURE: every fn takes the commit collection as a plain argument, so a literal
   commit vector exercises the whole calculation. Applying a merged patch and
   gating it behind behavior-iso is a SEPARATE, effectful step (CARTO-RBT-A2);
   commute? alone is syntactically blind and must not be trusted unverified
   (memory: an earlier design decision)."
  (:require [hive-dsl.result :as r]
            [hive-carto.artisan.action-algebra.log :as log]
            [hive-carto.artisan.carto.algebra.compose :as compose]
            [hive-carto.artisan.carto.kernel.patch :as patch]
            [malli.core :as m]
            [hive-carto.artisan.carto.algebra.schema :as ps]))

(defn branch-patch
  "Fold the forward CartoPatches of the commits applied after `base` on the
   branch ending at `tip` into one composed patch, in apply order.

   `log/commits-after` returns the path newest-first; refactor application
   order is oldest-first, so reverse before `concat-patch`. nil/empty commit
   patches are dropped by `concat-patch`. Returns `patch/empty-patch` when the
   tip IS the base (a fast-forward side contributes nothing)."
  [commits tip base]
  (->> (log/commits-after commits tip base)
       reverse
       (map :commit/patch)
       (apply patch/concat-patch)))

(defn plan-merge
  "Pure structural 3-way merge preview of branch tips `a-tip` and `b-tip` over
   the ActionLog commit collection `commits`.

   Returns one of:
     {:status :auto          :base <id>
      :merged-patch <CartoPatch> :a-patch <p> :b-patch <p>
      :a-tip <id> :b-tip <id>}
     {:status :conflict      :base <id>
      :conflicts [<conflict>...]  :a-patch <p> :b-patch <p>
      :a-tip <id> :b-tip <id>}
     {:status :disjoint-roots}            ;; tips share no common ancestor
     {:status :unknown-tip   :tip <id>}   ;; a tip id is absent from `commits`

   The :auto/:conflict results echo `:a-tip`/`:b-tip` so the effectful merge
   (CARTO-RBT-A2b) maps a ref-designated target tip to its source tip without
   re-deriving them. READ-ONLY: no filesystem, no store, no schema change. The
   :auto path's `:merged-patch` is a candidate ONLY — apply + behavior-iso
   gating is A2."
  [commits a-tip b-tip]
  (let [idx (log/by-id commits)]
    (cond
      (not (contains? idx a-tip)) {:status :unknown-tip :tip a-tip}
      (not (contains? idx b-tip)) {:status :unknown-tip :tip b-tip}
      :else
      (if-let [base (log/merge-base commits a-tip b-tip)]
        (let [pa  (branch-patch commits a-tip base)
              pb  (branch-patch commits b-tip base)
              res (compose/merge-patches pa pb)]
          (if (r/ok? res)
            {:status       :auto
             :base         base
             :merged-patch (:patch (:ok res))
             :a-patch      pa
             :b-patch      pb
             :a-tip        a-tip
             :b-tip        b-tip}
            {:status    :conflict
             :base      base
             :conflicts (:conflicts res)
             :a-patch   pa
             :b-patch   pb
             :a-tip     a-tip
             :b-tip     b-tip}))
        {:status :disjoint-roots}))))

;; =============================================================================
;; Contracts
;; =============================================================================

(def MergeResult
  "`plan-merge`'s answer, one map per :status."
  [:multi {:dispatch :status}
   [:auto [:map [:status [:= :auto]] [:base log/CommitId] [:merged-patch ps/Patch]
           [:a-patch ps/Patch] [:b-patch ps/Patch] [:a-tip log/CommitId] [:b-tip log/CommitId]]]
   [:conflict [:map [:status [:= :conflict]] [:base log/CommitId] [:conflicts [:sequential :map]]
               [:a-patch ps/Patch] [:b-patch ps/Patch] [:a-tip log/CommitId] [:b-tip log/CommitId]]]
   [:disjoint-roots [:map [:status [:= :disjoint-roots]]]]
   [:unknown-tip [:map [:status [:= :unknown-tip]] [:tip log/CommitId]]]])

(m/=> branch-patch [:=> [:cat log/Commits log/CommitId log/CommitId] ps/Patch])
(m/=> plan-merge [:=> [:cat log/Commits log/CommitId log/CommitId] MergeResult])
