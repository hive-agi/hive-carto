;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.undo
  "Action Algebra — traversal verbs over the committed ActionLog.

   The editor-undo analogues (`C-z`, vim `u`), made more invertible because
   the history is durable in datahike and each step is a whole semantic
   Action with a byte-exact inverse:

     undo       — invert the HEAD commit; HEAD <- parent
     redo        — re-apply a reverted child of HEAD; HEAD -> that child
     undo-to     — invert back to a target commit (replay-style)
     checkout    — reconstruct the workspace at a commit on the current line
     revert      — SELECTIVE: undo a mid-history commit while KEEPING later
                   commits, gated by patch-algebra commute? (partial order —
                   the capability vim's total-order undo-tree cannot express)

   Effectful (filesystem + store); composes `log` (pure DAG) + `store`
   (datahike) + `patch-apply` (filesystem apply/rollback). Every undo has a
   TRIPLE guarantee, tried in order, each LOUD on failure before the next:
     1. the semantic inverse Action (rename only), re-lowered against the LIVE
        territory — the true reverse-rename that survives post-commit edits
        (AAMCP-F2c);
     2. the stored inverse patch (frozen snapshot-restore at plan time);
     3. the stored pre-edit filesystem snapshot (byte-exact)."
  (:require [hive-dsl.result :as r]
            [hive-carto.artisan.action-algebra.core :as aac]
            [hive-carto.artisan.action-algebra.log :as alog]
            [hive-carto.artisan.action-algebra.resolve-ctx :as rc]
            [hive-carto.artisan.action-algebra.store :as store]
            [hive-carto.artisan.carto.kernel.patch :as patch]
            [hive-carto.carto-editing.patch-apply :as papply]
            [hive-spi.log.ports :as log]
            [hive-carto.artisan.action-algebra.invert :as invert]
            [malli.core :as m]))

(defn- apply-opts [ctx]
  (cond-> {} (:scope ctx) (assoc :scope (:scope ctx))))

;; =============================================================================
;; Single-commit undo effect — triple guarantee (reverse-action → patch → snapshot)
;; =============================================================================

(defn- relower-inverse-action!
  "Re-lower a stored semantic inverse Action against the LIVE territory and
   apply it. This is what makes the rename inverse a true reverse-rename: it
   resolves the *current* callers of the renamed symbol at undo time, not the
   set frozen into a snapshot patch at plan time.

   Rejects a re-lowering that touches FEWER forms than `forward-patch` — a
   stale caller graph (KG lagging the commit) drops caller ops, and a clean-
   applying half-rename would leave callers dangling. r/ok <apply> | r/err."
  [inv-action forward-patch ctx]
  (let [scope   (:scope ctx)
        rctx    (rc/resolve-ctx {:qn       (:qn inv-action)
                                 :new-name (:new-name inv-action)
                                 :scope    scope
                                 :verb     (:adt/variant inv-action)})
        verdict (aac/plan inv-action rctx)
        inv-pat (get-in verdict [:ok :patch])]
    (cond
      (r/err? verdict)
      (r/err :inverse-action-plan-failed {:action inv-action :detail verdict})

      (nil? inv-pat)
      (r/err :inverse-action-no-patch
             {:action inv-action :status (:patch-status (:ok verdict))})

      (not (invert/relowered-covers-forward? forward-patch inv-pat))
      (r/err :inverse-action-incomplete
             {:action      inv-action
              :forward-ops (invert/count-form-ops forward-patch)
              :inverse-ops (invert/count-form-ops inv-pat)})

      :else
      (papply/apply-patch! inv-pat (apply-opts ctx)))))

(defn- undo-effect!
  "Undo one commit's on-disk effect via the triple guarantee: re-lower its
   semantic inverse Action (live reverse-rename), else apply its stored inverse
   patch, else restore the captured pre-edit snapshot. Each step is LOUD on
   failure before the next is tried. Returns r/ok {:via ..} | r/err.

   The reverse-action re-lowering is gated on completeness vs the forward
   patch: an incomplete re-lowering (stale caller graph) is rejected and the
   frozen inverse patch / snapshot — both byte-exact — take over.

   The snapshot restore is conditional on the commit's :commit/post-images: a
   file edited after the commit is not overwritten, and the undo fails with
   :undo-failed carrying :rollback-conflicts. Commits without recorded
   post-images restore unconditionally."
  [commit ctx]
  (let [cid        (:commit/id commit)
        inv-action (:commit/inverse-action commit)
        inv        (:commit/inverse commit)
        snapshot   (:commit/snapshot commit)
        restore!   (fn [] (papply/rollback-report! snapshot (:commit/post-images commit)))
        ;; strategy 2: frozen snapshot-restore patch
        try-patch  (fn []
                     (if inv
                       (let [res (papply/apply-patch! inv (apply-opts ctx))]
                         (if (r/err? res)
                           (do (log/warn "action-undo: inverse patch failed — falling back to snapshot"
                                         {:commit-id cid :detail res})
                               (let [rb (restore!)]
                                 (if (:ok? rb)
                                   (r/ok {:via :snapshot :commit-id cid})
                                   (r/err :undo-failed (cond-> {:commit-id cid :detail res}
                                                         (seq (:conflicts rb))
                                                         (assoc :rollback-conflicts (:conflicts rb)))))))
                           (r/ok {:via :inverse :commit-id cid :apply (:ok res)})))
                       ;; strategy 3: byte-exact snapshot
                       (let [rb (restore!)]
                         (if (:ok? rb)
                           (r/ok {:via :snapshot :commit-id cid})
                           (r/err :undo-failed (cond-> {:commit-id cid
                                                        :reason :no-inverse-no-snapshot}
                                                 (seq (:conflicts rb))
                                                 (assoc :reason :rollback-conflicts
                                                        :rollback-conflicts (:conflicts rb))))))))]
    (if inv-action
      (let [res (relower-inverse-action! inv-action (:commit/patch commit) ctx)]
        (if (r/err? res)
          (do (log/warn "action-undo: reverse-action re-lower failed — falling back to inverse patch/snapshot"
                        {:commit-id cid :inverse-action inv-action :detail res})
              (try-patch))
          (r/ok {:via :reverse-action :commit-id cid :apply (:ok res)})))
      (try-patch))))

;; =============================================================================
;; Single-commit redo effect (re-apply forward patch)
;; =============================================================================

(defn- redo-effect!
  "Re-apply a commit's forward patch. Returns r/ok {:apply ..} | r/err."
  [commit ctx]
  (let [res (papply/apply-patch! (:commit/patch commit) (apply-opts ctx))]
    (if (r/err? res)
      res
      (r/ok {:via :forward :commit-id (:commit/id commit) :apply (:ok res)}))))

;; =============================================================================
;; undo / redo
;; =============================================================================

(defn undo
  "Undo the HEAD commit, move HEAD to its parent. r/ok {:undone :head :via}
   | r/err :nothing-to-undo | r/err :undo-failed."
  [ctx]
  (store/with-history-lock
   (if-let [head (store/head-commit)]
     (let [res (undo-effect! head ctx)]
       (if (r/err? res)
         res
         (do (store/advance-head! (:commit/id head) (:commit/parent-id head)
                                  (store/reverted-tx true [(:commit/id head)]))
             (r/ok {:undone (:commit/id head)
                    :head   (:commit/parent-id head)
                    :via    (:via (:ok res))}))))
     (r/err :nothing-to-undo {}))))

(def Ctx
  "Traversal context. Only `:scope` is read (forwarded to patch-apply)."
  [:maybe :map])

(def UndoResult
  "r/ok of a verb-specific map, or r/err with a keyword category."
  [:or [:map [:ok :map]] [:map [:error :keyword]]])

(m/=> undo [:=> [:cat Ctx] UndoResult])

(defn- redo-onto!
  "Re-apply `target` (a reverted child of HEAD) and advance HEAD to it.
   r/ok {:redone :head} | r/err."
  [target ctx]
  (let [res (redo-effect! target ctx)]
    (if (r/err? res)
      res
      (do (store/advance-head! (:commit/parent-id target) (:commit/id target)
                               (store/reverted-tx false [(:commit/id target)]))
          (r/ok {:redone (:commit/id target) :head (:commit/id target)})))))

(defn redo-branches
  "List the reverted children of HEAD — the commits a redo could re-apply.
   The undo-tree shape is already in `:commit/parent-id`; this is the
   read-only navigator over it. r/ok {:head head-id :branches [candidate]}.
   `:branches` is newest-first; empty when there is nothing to redo."
  [_ctx]
  (let [head-id (some-> (store/head-commit) :commit/id)
        commits (store/load-log)]
    (r/ok {:head head-id :branches (alog/redo-candidates commits head-id)})))

(m/=> redo-branches
  [:=> [:cat Ctx] [:map [:ok [:map [:head [:maybe :string]] [:branches [:vector :map]]]]]])

(defn redo-to
  "Re-apply a SPECIFIC reverted child of HEAD, advancing HEAD to it — the
   explicit divergence selector. `commit-id` must be a current redo candidate
   (a reverted direct child of HEAD); a non-candidate is rejected LOUD with
   the live option set rather than silently redone.
   r/ok {:redone :head} | r/err :not-a-redo-candidate {:commit-id :head :branches}."
  [commit-id ctx]
  (store/with-history-lock
   (let [head-id    (some-> (store/head-commit) :commit/id)
         commits    (store/load-log)
         candidates (alog/redo-candidates commits head-id)
         target     (when (some #(= commit-id (:commit/id %)) candidates)
                      (store/load-commit commit-id))]
     (if-not target
       (r/err :not-a-redo-candidate
              {:commit-id commit-id :head head-id :branches candidates})
       (redo-onto! target ctx)))))

(m/=> redo-to [:=> [:cat [:maybe :string] Ctx] UndoResult])

(defn redo
  "Re-apply the reverted child of HEAD, advancing HEAD to it. Linear undo →
   exactly one candidate → re-applied. Divergent fan-out → MORE than one
   reverted child → r/err :ambiguous-redo carrying the options (the caller
   picks via `redo-to`) instead of guessing the most-recent one.
   r/ok {:redone :head} | r/err :nothing-to-redo | r/err :ambiguous-redo
   {:head :branches} | r/err."
  [ctx]
  (store/with-history-lock
   (let [head-id    (some-> (store/head-commit) :commit/id)
         commits    (store/load-log)
         candidates (alog/redo-candidates commits head-id)]
     (case (count candidates)
       0 (r/err :nothing-to-redo {})
       1 (redo-onto! (store/load-commit (:commit/id (first candidates))) ctx)
       (r/err :ambiguous-redo {:head head-id :branches candidates})))))

(m/=> redo [:=> [:cat Ctx] UndoResult])

;; =============================================================================
;; undo-to / checkout
;; =============================================================================

(defn undo-to
  "Undo commits from HEAD back until `target-id` is HEAD (target itself is
   kept). r/ok {:head target-id :undone [ids]} | r/err."
  [target-id ctx]
  (store/with-history-lock
  (let [commits (store/load-log)
        head    (store/head-commit)]
    (cond
      (nil? head)
      (r/err :nothing-to-undo {})

      (not (alog/on-branch? commits (:commit/id head) target-id))
      (r/err :not-on-branch {:commit-id target-id})

      :else
      (loop [cs     (alog/commits-after commits (:commit/id head) target-id)
             undone []]
        (if (empty? cs)
          (do (store/advance-head! (:commit/id head) target-id)
              (r/ok {:head target-id :undone undone}))
          (let [c   (first cs)
                res (undo-effect! c ctx)]
            (if (r/err? res)
              (r/err :undo-to-failed {:at (:commit/id c) :undone undone :detail res})
              (do (store/mark-reverted! (:commit/id c) true)
                  (recur (rest cs) (conj undone (:commit/id c))))))))))))

(m/=> undo-to [:=> [:cat [:maybe :string] Ctx] UndoResult])

(defn- replay-forward!
  "Re-apply forward patches from just-after `base-id` up to `target-id`
   (a descendant of `base-id`), advancing HEAD to target. Used both for the
   in-line forward checkout (base = current HEAD) and as the second leg of an
   off-branch checkout (base = the merge-base). r/ok {:head :redone} | r/err."
  [commits base-id target-id ctx]
  ;; commits-after target base = path from target down to (excl) base, newest
  ;; first; reversed = oldest-first apply order from child-of-base .. target.
  (loop [cs    (reverse (alog/commits-after commits target-id base-id))
         redone []]
    (if (empty? cs)
      (do (store/advance-head! base-id target-id)
          (r/ok {:head target-id :redone redone}))
      (let [c   (first cs)
            res (redo-effect! c ctx)]
        (if (r/err? res)
          (r/err :checkout-failed {:at (:commit/id c) :redone redone :detail res})
          (do (store/mark-reverted! (:commit/id c) false)
              (recur (rest cs) (conj redone (:commit/id c)))))))))

(defn- checkout-off-branch!
  "Cross-branch checkout via merge-base walk: HEAD and `target-id` sit on
   divergent lines, so undo HEAD back to their common ancestor (the merge-base)
   and replay forward from there to target. Two legs, each LOUD on failure.

   Models the off-branch result as a closed sum type rather than an ad-hoc map:
     r/ok  :checkout/rebased  {:head target :merge-base mb :undone [..] :redone [..]}
     r/err :off-branch        {:reason :no-merge-base ..}  — disjoint roots, no walk
     r/err :checkout-failed   {:reason :undo-leg|:replay-leg ..} — a leg's effect failed

   The undo leg reuses `undo-to`; the replay leg reuses `replay-forward!`."
  [commits head-id target-id ctx]
  (let [mb (alog/merge-base commits head-id target-id)]
    (if (nil? mb)
      (r/err :off-branch {:commit-id target-id :head head-id :reason :no-merge-base})
      (let [undo-res (undo-to mb ctx)]
        (if (r/err? undo-res)
          (r/err :checkout-failed
                 {:reason :undo-leg :merge-base mb :commit-id target-id :detail undo-res})
          ;; reload the log: undo-to flipped :reverted? flags on the undone commits
          (let [commits'   (store/load-log)
                replay-res (replay-forward! commits' mb target-id ctx)]
            (if (r/err? replay-res)
              (r/err :checkout-failed
                     {:reason :replay-leg :merge-base mb :commit-id target-id
                      :undone (:undone (:ok undo-res)) :detail replay-res})
              (r/ok {:adt/variant :checkout/rebased
                     :head        target-id
                     :merge-base  mb
                     :undone      (:undone (:ok undo-res))
                     :redone      (:redone (:ok replay-res))}))))))))

(defn checkout
  "Reconstruct the workspace at `target-id` on the CURRENT branch line:
   undo back to it when it is behind HEAD, replay forward to it when it is
   ahead. A target on a DIVERGENT branch is reached via a merge-base walk
   (undo to the common ancestor, replay forward to target); only genuinely
   disjoint histories (no shared ancestor) stay :off-branch.
   r/ok {:head target-id ...} | r/err."
  [target-id ctx]
  (store/with-history-lock
  (let [commits (store/load-log)
        head    (store/head-commit)
        head-id (some-> head :commit/id)]
    (cond
      (nil? (store/load-commit target-id))
      (r/err :unknown-commit {:commit-id target-id})

      (= target-id head-id)
      (r/ok {:head head-id :noop true})

      ;; target behind HEAD (an ancestor) -> undo back to it
      (alog/on-branch? commits head-id target-id)
      (undo-to target-id ctx)

      ;; HEAD behind target (target is a descendant) -> replay forward
      (alog/on-branch? commits target-id head-id)
      (replay-forward! commits head-id target-id ctx)

      ;; divergent branches sharing an ancestor -> merge-base walk
      :else
      (checkout-off-branch! commits head-id target-id ctx)))))

(m/=> checkout [:=> [:cat [:maybe :string] Ctx] UndoResult])

;; =============================================================================
;; revert — selective, commute?-gated (the novel partial-order op)
;; =============================================================================

(defn revert
  "Selectively undo `target-id` while KEEPING every later commit, IFF
   target's patch commutes with each of them (disjoint resources). Applies
   target's inverse and APPENDS a new revert-commit (history is append-only,
   à la `git revert`) whose forward patch is target's inverse and whose
   inverse is target's patch — so the revert is itself undoable.

   r/ok {:reverted target-id :revert-commit id :head id}
   r/err :unknown-commit | :nothing-to-revert | :not-on-branch
   r/err :conflicts {:blockers [later-commit-ids]} when unsafe."
  [target-id ctx]
  (store/with-history-lock
  (let [commits (store/load-log)
        head    (store/head-commit)
        head-id (some-> head :commit/id)
        target  (store/load-commit target-id)]
    (cond
      (nil? target)
      (r/err :unknown-commit {:commit-id target-id})

      (nil? head)
      (r/err :nothing-to-revert {})

      (not (alog/on-branch? commits head-id target-id))
      (r/err :not-on-branch {:commit-id target-id})

      :else
      (let [blockers (alog/revert-blockers commits head-id target-id)]
        (if (seq blockers)
          (r/err :conflicts
                 {:blockers blockers
                  :detail "target patch shares resources with later commits"})
          (let [res (undo-effect! target ctx)]
            (if (r/err? res)
              res
              (let [rc (alog/make-commit
                        {:id              (str (java.util.UUID/randomUUID))
                         :parent-id       head-id
                         :timestamp       (java.util.Date.)
                         :action          {:adt/type    :Action
                                           :adt/variant :action/revert
                                           :reverts     target-id}
                         :patch           (or (:commit/inverse target) patch/empty-patch)
                         :inverse         (or (:commit/patch target) patch/empty-patch)
                         :conformal-delta {}
                         :snapshot        {}})]
                (if (store/skipped? (store/append-commit! rc {:advance-head [head-id (:commit/id rc)]}))
                  ;; Above the hard cap: the inverse is on disk but the log
                  ;; holds no revert commit, so HEAD and the target stay put.
                  (r/err :action-log/skipped-hard-cap
                         {:skipped true :reverted target-id :head head-id :via (:via (:ok res))})
                  (do (store/mark-reverted! target-id true)
                      (r/ok {:reverted      target-id
                             :revert-commit (:commit/id rc)
                             :head          (:commit/id rc)
                             :via           (:via (:ok res))}))))))))))))

(m/=> revert [:=> [:cat [:maybe :string] Ctx] UndoResult])
