;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.log
  "Action Algebra — the ActionLog: an append-only DAG of action-commits.

   A committed Action becomes an ActionCommit: a value that records the
   intent, the forward CartoPatch, its inverse (the undo patch), the
   conformal-delta, and a pre-edit filesystem snapshot. Commits link by
   `:commit/parent-id`, so the log is a tree — the undo-tree (twin of
   `conversation-patch.replay`'s turn-seq, whose `:turn/parent-turn-id`
   plays the same role).

   This namespace is PURE: the ActionCommit shape (data) plus DAG
   traversal and the selective-revert gate (calculation). No IO, no
   atoms — the datahike persistence lives in `store`, the filesystem
   effects in `commit`/`undo`. Every fn here takes the commit collection
   (and, where relevant, the current HEAD id) as plain arguments so a
   literal vector exercises the whole calculation in a unit test.

   The selective-revert gate is what makes this richer than an editor
   undo-tree: because patches carry resource anchors, `commute?`
   (`patch-algebra`) decides whether a mid-history commit can be reverted
   while KEEPING later commits — a partial order, not vim's total order."
  (:require [hive-carto.artisan.carto.algebra :as palg]
            [hive-carto.cartography.verify.certificate :as cert]
            [hive-contracts.candidate.world :as world]
            [malli.core :as m]))

;; =============================================================================
;; ActionCommit — data
;; =============================================================================

(defn make-commit
  "Build an ActionCommit map. PURE — `id` (and `timestamp`, when temporal
   ordering matters) are supplied by the caller; the effectful layers mint
   them. `parent-id` nil marks a root commit.

   Required: id. Optional: parent-id, merge-parent-id, timestamp, action,
   patch, inverse, inverse-action, conformal-delta, snapshot, post-images,
   verification, certificate, source-world, target-world, patch-digest,
   reproject-scope.

   `merge-parent-id` is the SECOND parent of a merge commit (CARTO-RBT-A3,
   first-parent-linear): nil for every ordinary commit; set only when this
   commit records a merge, where `parent-id` is the target/first parent and
   `merge-parent-id` is the source/feature tip. Traversal helpers follow the
   FIRST parent only — the second parent is provenance.

   `inverse-action` is the semantic reverse Action (rename only) re-lowered
   against the live territory at undo time; `inverse` is the frozen
   snapshot-restore patch — the byte-exact fallback when re-lowering fails.

   `post-images` is {canonical-path sha256-or-nil} of what the apply left on
   disk; a snapshot undo restores only files still at that hash. nil means
   unknown.

   `verification` is the behaviour verdict (av/classify or the merge gate
   verdict) that allowed this commit — nil when no oracle ran (CARTO-RBT-B0b).

   `certificate` is the proof witness for this transition. Omission is
   represented by `cert/unknown-certificate`, never by the proven identity.

   `source-world` and `target-world` bind that witness to reconstructable
   WorldRefs. `patch-digest` binds it to exact patch data and defaults to the
   deterministic digest of `patch`. Legacy commits may omit the worlds and are
   consequently explicit unbound transitions in an ordered path witness.

   `reproject-scope` is the project scope owing a post-commit carto
   re-projection; nil once done or never owed (CARTO-RBT-A4)."
  [{:keys [id parent-id merge-parent-id timestamp action patch inverse
           inverse-action conformal-delta snapshot post-images verification
           certificate source-world target-world patch-digest reproject-scope]}]
  {:commit/id              id
   :commit/parent-id       parent-id
   :commit/merge-parent-id merge-parent-id
   :commit/timestamp       timestamp
   :commit/action          action
   :commit/patch           patch
   :commit/inverse         inverse
   :commit/inverse-action  inverse-action
   :commit/conformal-delta conformal-delta
   :commit/snapshot        (or snapshot {})
   :commit/post-images     post-images
   :commit/verification    verification
   :commit/certificate     (or certificate cert/unknown-certificate)
   :commit/source-world    source-world
   :commit/target-world    target-world
   :commit/patch-digest    (or patch-digest
                               (when (some? patch)
                                 (world/sha256 patch)))
   :commit/reproject-scope reproject-scope
   :commit/applied?        true
   :commit/reverted?       false})

;; =============================================================================
;; DAG traversal — calculation
;; =============================================================================

(defn by-id
  "Index a commit collection by `:commit/id`."
  [commits]
  (into {} (map (juxt :commit/id identity)) commits))

(defn children-of
  "Commits whose `:commit/parent-id` is `id` (nil `id` selects roots)."
  [commits id]
  (filterv #(= id (:commit/parent-id %)) commits))

(defn redo-candidates
  "The reverted children of `head-id` — the commits a redo could re-apply,
   newest first. A linear undo leaves exactly one; a divergent fan-out (an
   undo followed by a NEW commit, then another undo) leaves several siblings,
   and redo must then disambiguate rather than guess. Each candidate is a
   compact descriptor (a closed `:adt/variant :redo-candidate` value):

     {:adt/type :redo-candidate
      :commit/id id :commit/parent-id head-id
      :commit/timestamp ts :commit/action action}"
  [commits head-id]
  (->> (children-of commits head-id)
       (filter :commit/reverted?)
       (sort-by :commit/timestamp)
       reverse
       (mapv (fn [c]
               {:adt/type         :redo-candidate
                :commit/id        (:commit/id c)
                :commit/parent-id (:commit/parent-id c)
                :commit/timestamp (:commit/timestamp c)
                :commit/action    (:commit/action c)}))))

(defn path-to-root
  "Commits from `id` up to the root, `id` first and root last. Empty when
   `id` is unknown."
  [commits id]
  (let [idx (by-id commits)]
    (loop [cur id
           acc []]
      (if-let [c (get idx cur)]
        (recur (:commit/parent-id c) (conj acc c))
        acc))))

(defn ancestors-of
  "Strict ancestors of `id` (parent first, root last)."
  [commits id]
  (vec (rest (path-to-root commits id))))

(defn descendants-of
  "All commits transitively below `id` (depth-first)."
  [commits id]
  (let [direct (children-of commits id)]
    (into (vec direct)
          (mapcat #(descendants-of commits (:commit/id %)))
          direct)))

(defn commits-after
  "Commits applied after `target-id` on the branch ending at `head-id`,
   newest first. Equivalently: the path from HEAD down to (but excluding)
   target. Empty when target is not on that branch."
  [commits head-id target-id]
  (let [path (path-to-root commits head-id)]
    (if (some #(= target-id (:commit/id %)) path)
      (vec (take-while #(not= target-id (:commit/id %)) path))
      [])))

(defn on-branch?
  "True iff `target-id` lies on the path from `head-id` to the root."
  [commits head-id target-id]
  (boolean (some #(= target-id (:commit/id %))
                 (path-to-root commits head-id))))

(defn merge-base
  "The deepest common ancestor of `a` and `b` — the `:commit/id` where the two
   branch lines join (git's merge-base). Walks `a`'s path-to-root oldest-last
   and returns the FIRST id (nearest to `a`) that also lies on `b`'s path-to-
   root, so a commit that is itself an ancestor of the other is its own base.
   nil when either id is unknown or the two share no ancestor (distinct roots).

   Pure: built from `path-to-root`, so a literal commit vector exercises it."
  [commits a b]
  (let [b-ids (into #{} (map :commit/id) (path-to-root commits b))]
    (some (fn [c] (when (b-ids (:commit/id c)) (:commit/id c)))
          (path-to-root commits a))))

;; =============================================================================
;; Selective-revert gate — calculation
;; =============================================================================

(defn revert-blockers
  "Later commits (on the branch ending at `head-id`) whose forward patch
   shares resources with `target-id`'s patch — the commits that make a
   selective revert unsafe. Empty vec ⇒ revert is safe. An inverse touches
   the same resources as its forward patch, so testing the forward patches
   is sufficient."
  [commits head-id target-id]
  (let [idx    (by-id commits)
        target (get idx target-id)]
    (if (nil? target)
      []
      (->> (commits-after commits head-id target-id)
           (remove (fn [c] (palg/commute? (:commit/patch target) (:commit/patch c))))
           (mapv :commit/id)))))

(defn commutes-with-later?
  "True iff `target-id` can be reverted while keeping every later commit on
   the branch ending at `head-id` (i.e. there are no `revert-blockers`)."
  [commits head-id target-id]
  (empty? (revert-blockers commits head-id target-id)))

;; =============================================================================
;; Contracts
;; =============================================================================

(def CommitId
  "An ActionCommit id. The effectful layers mint uuid strings; the calculation
   only compares ids, so any value is an id and nil marks 'no parent'."
  [:any {:gen/elements ["c1" "c2" "c3" "c4" nil]}])

(def Commit
  "An ActionCommit as the DAG traversal reads it: an id and an optional first
   parent. Open, so a full `make-commit` value conforms."
  [:map
   [:commit/id CommitId]
   [:commit/parent-id {:optional true} CommitId]])

(def Commits
  "A commit collection, in any order. The log is a tree, so a collection is
   ACYCLIC: it generates as commits c1..cN where each parent is an earlier
   commit or nil (a cyclic parent chain is not a log and would never reach a
   root)."
  [:sequential {:gen/schema [:vector {:max 6} [:int {:min 0 :max 6}]]
                :gen/fmap (fn [picks]
                            (vec (map-indexed
                                  (fn [i p]
                                    {:commit/id (str "c" (inc i))
                                     :commit/parent-id (when (and (pos? i) (pos? p))
                                                         (str "c" (inc (mod p i))))})
                                  picks)))}
   Commit])

(m/=> make-commit [:=> [:cat [:map [:id CommitId]]]
                   [:map [:commit/id CommitId] [:commit/parent-id CommitId]
                    [:commit/snapshot :map] [:commit/certificate :map]
                    [:commit/applied? :boolean] [:commit/reverted? :boolean]]])
(m/=> by-id [:=> [:cat Commits] [:map-of CommitId Commit]])
(m/=> children-of [:=> [:cat Commits CommitId] [:vector Commit]])
(m/=> redo-candidates [:=> [:cat Commits CommitId]
                       [:vector [:map [:adt/type [:= :redo-candidate]]
                                 [:commit/id CommitId] [:commit/parent-id CommitId]]]])
(m/=> path-to-root [:=> [:cat Commits CommitId] [:vector Commit]])
(m/=> ancestors-of [:=> [:cat Commits CommitId] [:vector Commit]])
(m/=> descendants-of [:=> [:cat Commits CommitId] [:vector Commit]])
(m/=> commits-after [:=> [:cat Commits CommitId CommitId] [:vector Commit]])
(m/=> on-branch? [:=> [:cat Commits CommitId CommitId] :boolean])
(m/=> merge-base [:=> [:cat Commits CommitId CommitId] [:maybe CommitId]])
(m/=> revert-blockers [:=> [:cat Commits CommitId CommitId] [:vector CommitId]])
(m/=> commutes-with-later? [:=> [:cat Commits CommitId CommitId] :boolean])
