;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.suggest.scorers.centrality
  "Centrality scorers: PageRank + betweenness as IClusterScorer impls.

   Both share the cluster-level aggregation contract:
     :cohesion    — density (|internal|/|edges touching cluster|)
     :coupling    — 1 − cohesion
     :conductance — boundary edges / (2·internal + boundary)
     :size        — |cluster|

   Plus an algorithm-specific extra:
     :pagerank    — mean PageRank over cluster nodes
     :betweenness — mean betweenness over cluster nodes

   Per-node scores are also exposed as standalone fns (pagerank-scores,
   betweenness-scores) — fed into M2.4 keystone detector without cluster
   context.

   M1.4 of the carto graph-native power-up (EPIC 20260430013944-45c4acca).

   Registration:
     (defmethod p/make-scorer :pagerank    [opts] (->PageRankScorer opts))
     (defmethod p/make-scorer :betweenness [_]    (->BetweennessScorer))"
  (:require [hive-carto.artisan.carto.suggest.protocols :as p]
            [hive-carto.artisan.carto.suggest.scorers.centrality-backends :as be]))

;;; ============================================================================
;;; Graph helpers
;;; ============================================================================

(defn- adjacency
  "Undirected adjacency {node → #{neighbours}} from an edge seq."
  [edges]
  (reduce (fn [adj [a b]]
            (-> adj
                (update a (fnil conj #{}) b)
                (update b (fnil conj #{}) a)))
          {}
          edges))

(defn- all-nodes
  [edges]
  (into #{} cat edges))

;;; ============================================================================
;;; PageRank (power iteration, undirected)
;;; ============================================================================

(defn pagerank-scores
  "PageRank over the undirected graph implied by `edges`.

   Returns {node → score}; scores sum to ~1.0.

   Opts: {:damping 0.85 :iters 30 :tol 1e-6 :backend :auto}

   `:backend` selects an `IPageRankBackend` impl from
   `centrality-backends/registry`. `:auto` (default) picks by graph size.
   See `centrality-backends` ns docstring for the LSP contract and
   per-backend semantics."
  ([edges] (pagerank-scores edges {}))
  ([edges {:keys [backend] :or {backend :auto} :as opts}]
   (let [b (be/resolve-backend backend edges)]
     (be/-pagerank b edges (dissoc opts :backend)))))

;;; ============================================================================
;;; Betweenness centrality (Brandes 2001, undirected, unnormalized)
;;; ============================================================================

(defn betweenness-scores
  "Unnormalized betweenness centrality (Brandes' O(V·E)) over the undirected
   graph implied by `edges`. Returns {node → score}.

   Each shortest path s↔t passing through v contributes σ_st(v)/σ_st."
  [edges]
  (let [adj   (adjacency edges)
        nodes (vec (all-nodes edges))
        cb    (atom (zipmap nodes (repeat 0.0)))]
    (doseq [s nodes]
      (let [stack (java.util.ArrayDeque.)
            preds (atom (zipmap nodes (repeat [])))
            sigma (atom (assoc (zipmap nodes (repeat 0)) s 1))
            dist  (atom (assoc (zipmap nodes (repeat -1)) s 0))
            queue (java.util.ArrayDeque.)]
        (.add queue s)
        (loop []
          (when-let [v (.poll queue)]
            (.push stack v)
            (doseq [w (adj v)]
              (when (neg? (long (@dist w)))
                (.add queue w)
                (swap! dist assoc w (inc (long (@dist v)))))
              (when (= (long (@dist w)) (inc (long (@dist v))))
                (swap! sigma update w + (long (@sigma v)))
                (swap! preds update w conj v)))
            (recur)))
        (let [delta (atom (zipmap nodes (repeat 0.0)))]
          (loop []
            (when-let [w (.poll stack)]
              (doseq [v (@preds w)]
                (swap! delta update v +
                       (* (/ (double (@sigma v)) (double (@sigma w)))
                          (+ 1.0 (double (@delta w))))))
              (when (not= w s)
                (swap! cb update w + (double (@delta w))))
              (recur))))))
    @cb))

;;; ============================================================================
;;; Cluster-level metrics
;;; ============================================================================

(defn- cluster-base-metrics
  "Four-key contract minimum given a cluster + graph edges."
  [cluster edges]
  (let [internal (count (filter (fn [[a b]] (and (cluster a) (cluster b))) edges))
        external (count (filter (fn [[a b]]
                                  (or (and (cluster a) (not (cluster b)))
                                      (and (not (cluster a)) (cluster b))))
                                edges))
        total    (+ internal external)
        cohesion (if (zero? total) 0.0 (/ (double internal) total))
        denom    (+ (* 2 internal) external)
        conduct  (if (zero? denom) 0.0 (/ (double external) denom))]
    {:cohesion    cohesion
     :coupling    (- 1.0 cohesion)
     :conductance conduct
     :size        (count cluster)}))

(defn- cluster-mean
  [scores cluster]
  (let [vs (keep scores cluster)]
    (if (seq vs)
      (/ (reduce + 0.0 vs) (count vs))
      0.0)))

;;; ============================================================================
;;; IClusterScorer impls
;;; ============================================================================

(defrecord PageRankScorer [opts]
  p/IClusterScorer
  (score [_ cluster {:keys [edges]}]
    (let [base   (cluster-base-metrics cluster edges)
          scores (pagerank-scores edges (or opts {}))]
      (assoc base :pagerank (cluster-mean scores cluster)))))

(defrecord BetweennessScorer []
  p/IClusterScorer
  (score [_ cluster {:keys [edges]}]
    (let [base   (cluster-base-metrics cluster edges)
          scores (betweenness-scores edges)]
      (assoc base :betweenness (cluster-mean scores cluster)))))

(defmethod p/make-scorer :pagerank
  [opts]
  (->PageRankScorer (dissoc opts :type)))

(defmethod p/make-scorer :betweenness
  [_]
  (->BetweennessScorer))
