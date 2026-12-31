;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.candidate.transposition
  "Transposition table for candidate path search: the move space is a DAG.

   Independent moves COMMUTE, so A·B and B·A reach one destination. Searching
   that space as a tree re-derives every ordering of the same move set. Two
   tools exploit it:

   * `path-key` — a canonical, order-independent state key. Paths whose edges
     pairwise commute key on their edge SET; any non-commuting pair keeps the
     exact ordered sequence. The pareto path search drops a child whose key it
     has already admitted (post-observation, always safe).

   * `canonical-successor?` — a sleep-set rule a next-edge source applies
     BEFORE certification: a move that commutes with the path's last edge may
     follow it only in canonical order, so the transposed twin is never
     certified at all. Every trace keeps its least representative, which
     satisfies the rule, so no destination is lost.

   Commutation is CONSERVATIVE and abstains when unsure: an unknown footprint,
   a shared file, a shared qn (one move creating the other's target), a shared
   namespace, or a dependency edge between the qns all read as NOT commuting.
   Pre-certification commutation additionally REQUIRES a `depends?` oracle
   from the index — the action alone does not show caller rewrites, so
   without the oracle it abstains."
  (:require [clojure.set :as set]
            [hive-carto.artisan.carto.algebra.anchor :as anchor]
            [hive-carto.artisan.carto.kernel.patch :as patch]
            [hive-contracts.candidate.world :as world]))

;;; ---------------------------------------------------------------------------
;;; L0 — footprints
;;; ---------------------------------------------------------------------------

(defn- non-blank [x]
  (when (and (string? x) (seq x)) x))

(defn- qn-ns [qn]
  (when (string? qn)
    (let [i (.indexOf ^String qn "/")]
      (when (pos? i) (subs qn 0 i)))))

(defn action-footprint
  "Files, qns and namespaces an action names, or nil when it names no file or
   no qn (an unknown footprint never commutes). A qn's own namespace is a
   resource: two moves OUT of one namespace share its source file and never
   commute at the action level."
  [action]
  (let [files (into #{} (keep non-blank)
                    [(:file action) (:to-file action) (:from-file action)
                     (:source-file action) (:target-file action)])
        qns (into #{} (keep non-blank)
                  [(:qn action) (:target-qn action) (:new-qn action)])]
    (when (and (seq files) (seq qns))
      {:files files
       :qns qns
       :nss (into #{} (keep qn-ns) qns)})))

(defn patch-footprint
  "Files, qns and namespaces every atomic op of `patch` anchors on, or nil
   when the patch is missing, empty, not a CartoPatch, or any op lacks a file."
  [p]
  (try
    (let [anchors (some->> (patch/flatten-patch p)
                           (map anchor/op-anchor)
                           (filter some?)
                           seq)]
      (when (and anchors (every? #(non-blank (:file %)) anchors))
        {:files (into #{} (map :file) anchors)
         :qns (into #{} (keep #(non-blank (:qn %))) anchors)
         :nss (into #{} (keep #(non-blank (:ns %))) anchors)}))
    (catch Throwable _ nil)))

(defn edge-footprint
  "Union of an edge's action and patch footprints; nil when the patch
   footprint is unknown."
  [edge]
  (when-let [pf (patch-footprint (:edge/patch edge))]
    (let [af (action-footprint (:edge/action edge))
          qns (into (:qns pf) (:qns af))]
      {:files (into (:files pf) (:files af))
       :qns qns
       :nss (-> (:nss pf #{})
                (into (:nss af))
                (into (keep qn-ns) qns))})))

;;; ---------------------------------------------------------------------------
;;; L1 — commutation
;;; ---------------------------------------------------------------------------

(defn- depends-either? [depends? qa qb]
  (boolean
   (some (fn [[a b]] (or (depends? a b) (depends? b a)))
         (for [a qa b qb] [a b]))))

(defn footprints-commute?
  "True only when both footprints are known, share no file, no qn and no
   namespace, and — when `depends?` is given — no qn of one depends on a qn of
   the other in either direction. Anything thrown reads as false."
  [depends? fa fb]
  (try
    (boolean
     (and fa fb
          (empty? (set/intersection (:files fa) (:files fb)))
          (empty? (set/intersection (:qns fa) (:qns fb)))
          (empty? (set/intersection (:nss fa #{}) (:nss fb #{})))
          (or (nil? depends?)
              (not (depends-either? depends? (:qns fa) (:qns fb))))))
    (catch Throwable _ false)))

(defn edges-commute?
  "Post-certification commutation of two CertifiedActions. The patch
   footprint is complete (caller rewrites are ops), so `depends?` is optional
   here and only ever makes the test stricter."
  ([a b] (edges-commute? nil a b))
  ([depends? a b]
   (footprints-commute? depends? (edge-footprint a) (edge-footprint b))))

(defn- pairwise? [pred xs]
  (let [v (vec xs) n (count v)]
    (every? true?
            (for [i (range n) j (range (inc i) n)]
              (boolean (pred (nth v i) (nth v j)))))))

;;; ---------------------------------------------------------------------------
;;; L2 — the canonical key (transposition table)
;;; ---------------------------------------------------------------------------

(defn path-key
  "Canonical state key of a CandidatePath. Order-independent exactly when
   every edge pair commutes; otherwise the ordered edge-id sequence. The
   source world, layout binding, baseline, objectives and migration cost are
   always part of the key, so two paths merge only under the same layout."
  ([path] (path-key nil path))
  ([depends? path]
   (let [edges (:path/edges path)]
     (world/sha256
      [(get-in path [:path/source :world/hash])
       ;; The OBSERVED target is part of the key: commuting orders reach one
       ;; world, so this never blocks a true transposition, and observations
       ;; that disagree are never collapsed.
       (get-in path [:path/target :world/hash])
       (:path/value path)
       (:path/baseline path)
       (:path/objectives path)
       (:path/migration-cost path)
       (if (pairwise? #(edges-commute? depends? %1 %2) edges)
         [:set (vec (sort (map :edge/patch-digest edges)))]
         [:seq (mapv :edge/id edges)])]))))

;;; ---------------------------------------------------------------------------
;;; L3 — pre-certification sleep-set rule
;;; ---------------------------------------------------------------------------

(defn action-order-key
  "Total, deterministic order on actions used to pick the canonical ordering."
  [action]
  (pr-str [(:qn action) (:to-file action) (:adt/variant action)]))

(defn canonical-successor?
  "May `action` extend `path` BEFORE it is certified (sleep-set rule)?

   False only when the action provably commutes with the path's last edge
   AND sorts before it: the canonical twin (this action first) reaches that
   destination, so certifying this order would pay for a transposition.
   The lexicographic normal form of every trace has no adjacent commuting
   inversion, so it always passes and no destination is lost.

   `footprint` is the caller's index-backed (fn [action] -> {:files :qns
   :nss} | nil). It must cover every file the action's patch WILL touch
   (source file, target file, caller rewrites); a nil footprint abstains and
   the action passes. Without a footprint fn nothing is ever pruned."
  [footprint depends? path action]
  (let [last-action (:edge/action (peek (:path/edges path)))]
    (not (boolean
          (and (ifn? footprint)
               last-action
               (footprints-commute? depends?
                                    (footprint last-action)
                                    (footprint action))
               (neg? (compare (action-order-key action)
                              (action-order-key last-action))))))))
