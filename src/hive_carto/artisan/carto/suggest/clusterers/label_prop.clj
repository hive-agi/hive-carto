;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.suggest.clusterers.label-prop
  "Seam-aware label-propagation clusterer over a WEIGHTED composite graph.

   Implements `IGraphClusterer` for monoliths whose call graph is one
   connected component (where connected-components degenerates to a single
   blob). Three additive weight layers turn the flat call graph into a
   community-bearing one:

     :w-call  (default 1.0)  — each intra-ns call edge
     :w-name  (default 0.5)  — name-token Jaccard affinity between any two
                               forms sharing ≥1 token (short names split on
                               `-`, `!?*` stripped): scaled `w-name * jaccard`
     :w-adj   (default 0.25) — source-line adjacency between consecutive
                               top-level forms (graph :lines, additive key)

   Propagation is DETERMINISTIC: async updates over nodes in sorted qn
   order; a node adopts the label with the highest incident weight sum,
   ties broken by keeping the current label if tied, else the
   lexicographically smallest label. Fixpoint or `:max-iters` (default 20).

   Size handling: communities below `:min-size` are dropped; communities
   above `:max-size` are re-propagated ONCE on their own subgraph with the
   call layer damped (`w-call * 0.25` — semantics dominate when structure
   is uniform); still-oversized results are dropped rather than presented
   as useless blobs (kanban 20260722130005).

   Pure. No external deps.

   Registration:
     (defmethod p/make-clusterer :label-propagation [cfg] (->LabelPropagation cfg))"
  (:require [clojure.string :as str]
            [hive-carto.artisan.carto.suggest.protocols :as p]))

;;; ============================================================================
;;; Name-token affinity
;;; ============================================================================

(defn name-tokens
  "Token set of a qn's short name: strip `!?*` decoration, split on `-`,
   drop blanks. `\"mark-scheduled!\"` -> #{\"mark\" \"scheduled\"}."
  [qn]
  (let [slash (str/last-index-of qn "/")
        short (if slash (subs qn (inc slash)) qn)]
    (into #{}
          (remove str/blank?)
          (-> short
              (str/replace #"[!?*]" "")
              (str/split #"-")))))

(defn jaccard
  "Jaccard similarity of two sets; 0.0 when either is empty.
   3-arity: IDF-weighted; each token contributes `(idf token)` instead of 1,
   so corpus-frequent tokens (handle, scan) glue far less than rare ones.
   `idf` is any token->weight fn; a nil weight counts as neutral 1.0, so
   partial maps work directly."
  ([a b]
   (jaccard a b (constantly 1.0)))
  ([a b idf]
   (if (or (empty? a) (empty? b))
     0.0
     (let [w (fn [t] (or (idf t) 1.0))
           i (reduce + 0.0 (map w (filter a b)))
           u (reduce + 0.0 (map w (into a b)))]
       (if (pos? u) (/ i u) 0.0)))))

;;; ============================================================================
;;; Composite weighted adjacency
;;; ============================================================================

(defn- add-weight
  "Accumulate undirected weight `w` on the (u,v) pair. Self-pairs ignored."
  [acc u v w]
  (if (= u v)
    acc
    (let [k (if (neg? (compare u v)) [u v] [v u])]
      (update acc k (fnil + 0.0) w))))

(defn composite-weights
  "Merge the three weight layers into one undirected {[u v] w} map (u < v).

   nodes — #{qn}; edges — #{[from to]} call edges; lines — {qn line};
   opts  — {:w-call :w-name :w-adj} (missing keys get the layer defaults).

   Name affinity uses IDF-weighted Jaccard over short-name tokens:
   idf(t) = ln(N / df(t)), so a token shared by most forms in the ns
   (\"handle\" in a handler ns) contributes almost nothing while a rare
   role token (\"persist\", \"degraded\") binds its cohort tightly."
  [nodes edges lines {:keys [w-call w-name w-adj]}]
  (let [w-call (or w-call 1.0)
        w-name (or w-name 0.5)
        w-adj  (or w-adj 0.25)
        sorted-nodes (vec (sort nodes))
        n      (max 1 (count nodes))
        tokens (into {} (map (fn [nd] [nd (name-tokens nd)])) nodes)
        df     (frequencies (mapcat tokens sorted-nodes))
        idf    (fn [t] (Math/log (/ (double n) (double (get df t 1)))))
        calls  (reduce (fn [acc [u v]] (add-weight acc u v w-call))
                       {} edges)
        named  (reduce (fn [acc [i u]]
                         (reduce (fn [a v]
                                   (let [j (jaccard (tokens u) (tokens v) idf)]
                                     (if (pos? j)
                                       (add-weight a u v (* w-name j))
                                       a)))
                                 acc
                                 (subvec sorted-nodes (inc i))))
                       calls
                       (map-indexed vector sorted-nodes))
        by-line (->> nodes
                     (filter lines)
                     (sort-by lines)
                     vec)]
    (reduce (fn [acc [u v]] (add-weight acc u v w-adj))
            named
            (map vector by-line (rest by-line)))))

(defn- weighted-adjacency
  "{node {neighbor weight}} view of a {[u v] w} pair map over `nodes`.
   Every node is present (isolated nodes map to {})."
  [nodes pair-weights]
  (reduce (fn [acc [[u v] w]]
            (-> acc
                (assoc-in [u v] w)
                (assoc-in [v u] w)))
          (into {} (map (fn [n] [n {}])) nodes)
          pair-weights))

;;; ============================================================================
;;; Deterministic label propagation
;;; ============================================================================

(defn- best-label
  "Label with the highest incident weight sum among `u`'s neighbors.
   Ties: keep `current` when it is among the best, else the
   lexicographically smallest label. nil when u has no neighbors."
  [adj labels u current]
  (let [scores (reduce (fn [acc [v w]]
                         (update acc (labels v) (fnil + 0.0) w))
                       {}
                       (get adj u {}))]
    (when (seq scores)
      (let [top (reduce max (vals scores))
            best (into (sorted-set)
                       (keep (fn [[l w]] (when (== w top) l)))
                       scores)]
        (if (contains? best current)
          current
          (first best))))))

(defn propagate
  "Run deterministic async label propagation. Returns {node label}."
  [nodes adj max-iters]
  (let [order (vec (sort nodes))]
    (loop [labels (into {} (map (fn [n] [n n])) order)
           iter   0]
      (if (>= iter max-iters)
        labels
        (let [labels' (reduce (fn [ls u]
                                (if-let [l (best-label adj ls u (ls u))]
                                  (assoc ls u l)
                                  ls))
                              labels
                              order)]
          (if (= labels' labels)
            labels
            (recur labels' (inc iter))))))))

(defn- communities
  "Group nodes by final label. Returns a seq of #{qn} sets, deterministic
   order (by smallest member)."
  [labels]
  (->> (group-by val labels)
       (map (fn [[_ kvs]] (into #{} (map key) kvs)))
       (sort-by #(first (sort %)))))

;;; ============================================================================
;;; Size enforcement
;;; ============================================================================

(defn- run-pass
  "One propagation pass over `nodes` with the given layer opts."
  [nodes edges lines opts max-iters]
  (let [pw  (composite-weights nodes edges lines opts)
        adj (weighted-adjacency nodes pw)]
    (communities (propagate nodes adj max-iters))))

(defn- split-oversized
  "Re-propagate an oversized community on its own subgraph with ONLY the
   name layer active (calls and line adjacency zeroed). Inside a monolith's
   dominant component, structure and layout are near-uniform (they are what
   fused the blob), so the split signal is the role vocabulary alone:
   name-only re-run scored 0.95 purity vs 0.75 for damped-calls on the
   handlers-SRP oracle. Single level; results still above max-size are
   dropped rather than presented as blobs."
  [cluster edges lines opts max-iters max-size]
  (let [sub-edges (into #{}
                        (filter (fn [[u v]] (and (cluster u) (cluster v))))
                        edges)
        name-only (assoc opts :w-call 0.0 :w-adj 0.0)
        subs      (run-pass cluster sub-edges lines name-only max-iters)]
    (filter #(<= (count %) max-size) subs)))

;;; ============================================================================
;;; IGraphClusterer impl
;;; ============================================================================

(defrecord LabelPropagation [cfg]
  p/IGraphClusterer
  (cluster [_ {:keys [nodes edges lines]} {:keys [min-size max-size]}]
    (let [lo        (or min-size 1)
          hi        (or max-size 10000)
          lines     (or lines {})
          max-iters (or (:max-iters cfg) 20)
          opts      (select-keys cfg [:w-call :w-name :w-adj])
          first-cut (run-pass nodes edges lines opts max-iters)
          sized     (mapcat (fn [c]
                              (if (> (count c) hi)
                                (split-oversized c edges lines opts max-iters hi)
                                [c]))
                            first-cut)]
      (into [] (filter #(>= (count %) lo)) sized))))

(defmethod p/make-clusterer :label-propagation
  [cfg]
  (->LabelPropagation (dissoc cfg :type)))
