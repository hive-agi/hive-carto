;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.suggest.clusterers.greedy
  "Greedy-cohesion clusterer: seed-and-expand local search.

   Implements `IGraphClusterer` by iterating unassigned nodes in descending
   degree order, using each as a cluster seed, and greedily absorbing
   neighbors that strictly increase the cluster's internal-edge cohesion.

     cohesion(S) = internal-edges(S) / (internal-edges(S) + boundary-edges(S))

   A cluster grows until (a) no unassigned neighbor improves cohesion, or
   (b) it reaches `:max-size`. Clusters below `:min-size` are dropped.

   Pure. No external deps. The cohesion fn is a private helper — this
   clusterer deliberately does NOT require `IClusterScorer` because the
   scorer's protocol is a *post-hoc* ranking metric contract, whereas the
   greedy step here is an internal algorithmic choice that must remain
   decoupled from downstream scoring knobs.

   Complexity: O(V log V) for the initial degree sort, plus O(V * k * d)
   for the expansion loop, where k = max-size and d = average degree
   (each expansion step scans the current frontier of candidates and
   recomputes cohesion incrementally).

   Registration:
     (defmethod p/make-clusterer :greedy-cohesion [_] (->GreedyCohesion))"
  (:require [hive-carto.artisan.carto.suggest.protocols :as p]))

;;; ============================================================================
;;; Undirected adjacency
;;; ============================================================================

(defn- build-adjacency
  "Build an undirected adjacency map {node #{neighbors}} from `edges`.
   Isolated nodes get an empty neighbor set so they may still seed
   singleton candidate clusters (which will then be filtered by min-size)."
  [nodes edges]
  (let [seed (into {} (map (fn [n] [n #{}])) nodes)]
    (reduce (fn [acc [u v]]
              (-> acc
                  (update u (fnil conj #{}) v)
                  (update v (fnil conj #{}) u)))
            seed
            edges)))

;;; ============================================================================
;;; Cohesion
;;; ============================================================================

(defn- edge-splits
  "Return [internal boundary] edge counts for the set `S` under undirected
   adjacency `adj`. Each undirected edge is counted exactly once:
     internal — both endpoints in S
     boundary — exactly one endpoint in S (the other is outside)
   Self-loops, if any sneak in, count as internal."
  [adj S]
  (loop [pending (seq S)
         internal 0
         boundary 0]
    (if-let [u (first pending)]
      (let [neighbors (get adj u #{})
            [i-inc b-inc]
            (reduce (fn [[i b] v]
                      (cond
                        (= u v)      [(inc i) b]          ; self-loop
                        (contains? S v) [(inc i) b]        ; both in S
                        :else           [i (inc b)]))     ; v outside S
                    [0 0]
                    neighbors)]
        (recur (next pending) (+ internal i-inc) (+ boundary b-inc)))
      ;; Each internal edge was counted from both endpoints; halve it.
      [(quot internal 2) boundary])))

(defn- cohesion
  "cohesion(S) = internal / (internal + boundary).
   Returns 0.0 for an empty or edge-less neighborhood to avoid NaN."
  [adj S]
  (let [[i b] (edge-splits adj S)
        denom (+ i b)]
    (if (zero? denom)
      0.0
      (double (/ i denom)))))

;;; ============================================================================
;;; Seed-and-expand
;;; ============================================================================

(defn- cluster-neighbors
  "All unassigned neighbors of any node in `cluster`. Excludes nodes
   already inside `cluster` itself."
  [adj cluster assigned]
  (persistent!
   (reduce (fn [acc u]
             (reduce (fn [a v]
                       (if (or (contains? cluster v)
                               (contains? assigned v))
                         a
                         (conj! a v)))
                     acc
                     (get adj u #{})))
           (transient #{})
           cluster)))

(defn- best-candidate
  "Return [candidate new-cohesion] that maximises cohesion(cluster ∪ #{c}).

   Tie-break: among candidates sharing the top new-cohesion, prefer the
   one with the most edges into the current cluster (tightest local
   connection); break any remaining tie by lexicographic order on the qn
   string for determinism. Returns nil if `candidates` is empty."
  [adj cluster candidates]
  (when (seq candidates)
    (let [score (fn [c]
                  (let [new-set  (conj cluster c)
                        coh      (cohesion adj new-set)
                        inbound  (count (filter cluster (get adj c #{})))]
                    [coh inbound c]))
          ;; Pick max by [coh, inbound]; for the lex tie-break we want the
          ;; *smallest* qn, so compare with a custom comparator.
          scored (map score candidates)
          best   (reduce (fn [a b]
                           (let [[ca ia qa] a
                                 [cb ib qb] b]
                             (cond
                               (> ca cb) a
                               (< ca cb) b
                               (> ia ib) a
                               (< ia ib) b
                               (neg? (compare qa qb)) a
                               :else b)))
                         scored)]
      [(nth best 2) (nth best 0)])))

(defn- grow-cluster
  "Seed-and-expand from `seed`. Returns the final #{qn} cluster.
   Stops when |cluster| = max-size OR no candidate strictly improves
   cohesion. `assigned` is the set of nodes already consumed by earlier
   seeds; they are never absorbed."
  [adj seed assigned max-size]
  (loop [cluster #{seed}
         cur-coh (cohesion adj #{seed})]
    (if (>= (count cluster) max-size)
      cluster
      (let [cands (cluster-neighbors adj cluster assigned)
            pick  (best-candidate adj cluster cands)]
        (if (nil? pick)
          cluster
          (let [[c new-coh] pick]
            (if (> new-coh cur-coh)
              (recur (conj cluster c) new-coh)
              cluster)))))))

(defn- greedy-clusters
  "Run the full seed-and-expand pass. Returns a seq of #{qn} sets,
   each at least `min-size` and at most `max-size`."
  [nodes edges min-size max-size]
  (let [adj       (build-adjacency nodes edges)
        by-degree (sort-by (fn [n] (- (count (get adj n #{})))) nodes)]
    (loop [seeds    by-degree
           assigned #{}
           acc      (transient [])]
      (if-let [seed (first seeds)]
        (if (contains? assigned seed)
          (recur (next seeds) assigned acc)
          (let [cluster     (grow-cluster adj seed assigned max-size)
                assigned'   (into assigned cluster)
                acc'        (if (>= (count cluster) min-size)
                              (conj! acc cluster)
                              acc)]
            (recur (next seeds) assigned' acc')))
        (persistent! acc)))))

;;; ============================================================================
;;; IGraphClusterer impl
;;; ============================================================================

(defrecord GreedyCohesion []
  p/IGraphClusterer
  (cluster [_ {:keys [nodes edges]} {:keys [min-size max-size]}]
    (let [lo (or min-size 1)
          hi (or max-size 10000)]
      (greedy-clusters nodes edges lo hi))))

(defmethod p/make-clusterer :greedy-cohesion
  [_]
  (->GreedyCohesion))
