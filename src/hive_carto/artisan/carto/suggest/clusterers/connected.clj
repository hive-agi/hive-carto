;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.suggest.clusterers.connected
  "Connected-components clusterer: each component = one cluster.

   Implements `IGraphClusterer` by flood-filling the undirected view of the
   qn dependency graph. Every maximal weakly-connected component becomes a
   single candidate cluster. Components are filtered by [min-size, max-size].

   Pure. No external deps. Deterministic up to hash-set iteration order.

   Registration:
     (defmethod p/make-clusterer :connected-components [_] (->ConnectedComponents))"
  (:require [hive-carto.artisan.carto.suggest.protocols :as p]))

;;; ============================================================================
;;; Undirected adjacency
;;; ============================================================================

(defn- build-adjacency
  "Build an undirected adjacency map {node #{neighbors}} from `edges`.
   Isolated nodes (present in `nodes` but not in any edge) get an empty
   neighbor set so the BFS seed loop visits them as singleton components."
  [nodes edges]
  (let [seed (into {} (map (fn [n] [n #{}])) nodes)]
    (reduce (fn [acc [u v]]
              (-> acc
                  (update u (fnil conj #{}) v)
                  (update v (fnil conj #{}) u)))
            seed
            edges)))

;;; ============================================================================
;;; BFS flood-fill
;;; ============================================================================

(defn- bfs-component
  "BFS from `start` over undirected `adj`. Returns the set of nodes reachable
   from `start` (inclusive). Pure — threads a visited accumulator through the
   frontier queue."
  [adj start]
  (loop [frontier (conj clojure.lang.PersistentQueue/EMPTY start)
         visited  #{start}]
    (if-let [node (peek frontier)]
      (let [neighbors (get adj node #{})
            new-ones  (remove visited neighbors)]
        (recur (into (pop frontier) new-ones)
               (into visited new-ones)))
      visited)))

(defn- undirected-components
  "Return a seq of #{qn} components covering every node in `nodes` under the
   undirected view of `edges`. Each node appears in exactly one component."
  [nodes edges]
  (let [adj (build-adjacency nodes edges)]
    (loop [remaining (set nodes)
           acc       (transient [])]
      (if-let [seed (first remaining)]
        (let [component (bfs-component adj seed)]
          (recur (apply disj remaining component)
                 (conj! acc component)))
        (persistent! acc)))))

;;; ============================================================================
;;; IGraphClusterer impl
;;; ============================================================================

(defrecord ConnectedComponents []
  p/IGraphClusterer
  (cluster [_ {:keys [nodes edges]} {:keys [min-size max-size]}]
    (let [lo (or min-size 1)
          hi (or max-size 10000)]
      (->> (undirected-components nodes edges)
           (filter (fn [c] (<= lo (count c) hi)))))))

(defmethod p/make-clusterer :connected-components
  [_]
  (->ConnectedComponents))
