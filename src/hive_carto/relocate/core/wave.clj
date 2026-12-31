;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.relocate.core.wave
  "Dependency stratification of a namespace set into relocation waves.

   NsAdjacency is the literal shape `{from-ns {to-ns weight}}`; an edge
   `from -> to` means `from` depends on `to`. Waves are computed over the
   moved set alone — `restrict-adjacency` first, `partition-waves` second.

   Pure. No IO."
  (:require [malli.core :as m]
            [hive-carto.relocate.core.schema :as schema]
            [hive-carto.structural.graph :as graph]))

;; ============================================================================
;; Restriction
;; ============================================================================

(defn restrict-adjacency
  "Adjacency limited to edges with both endpoints in `ns-set`. Every member of
   `ns-set` is a key in the result, mapping to {} when it has no kept edges."
  [ns-adjacency ns-set]
  (into (sorted-map)
        (map (fn [n]
               [n (into (sorted-map)
                        (filter (fn [[to _w]] (contains? ns-set to)))
                        (get ns-adjacency n))]))
        ns-set))

;; ============================================================================
;; Cycles
;; ============================================================================

(defn- unweighted
  [ns-adjacency]
  (update-vals ns-adjacency (comp vec sort keys)))

(defn find-cycles
  "Dependency cycles in `ns-adjacency` as vectors of namespace names — every
   SCC of size > 1, plus every self-looping namespace outside such an SCC.
   Empty when acyclic; members and components both sorted."
  [ns-adjacency]
  (let [sccs       (graph/find-sccs (unweighted ns-adjacency))
        multi      (into [] (filter #(< 1 (count %))) sccs)
        in-multi   (into #{} cat multi)
        components (into [] (map (comp vec sort)) multi)
        self-loops (into []
                         (comp (filter (fn [[from tos]]
                                         (and (contains? tos from)
                                              (not (contains? in-multi from)))))
                               (map (comp vector key)))
                         ns-adjacency)]
    (vec (sort (into components self-loops)))))

;; ============================================================================
;; Waves
;; ============================================================================

(defn partition-waves
  "Assign each namespace in `ns-adjacency` a dependency wave — a namespace with
   no intra-set dependencies is wave 0, and a wave-N namespace depends only on
   waves below N. Cycles are reported under `:cycles`, never broken.
   Returns `{:waves {ns-name int} :cycles [[ns-name]]}`."
  [ns-adjacency]
  {:waves  (into (sorted-map) (graph/tiers-from-adjacency ns-adjacency))
   :cycles (find-cycles ns-adjacency)})

;; ============================================================================
;; Contracts
;; ============================================================================

(m/=> restrict-adjacency
      [:=> [:cat schema/WeightedNsAdjacency [:set schema/NsName]]
       schema/WeightedNsAdjacency])

(m/=> find-cycles
      [:=> [:cat schema/WeightedNsAdjacency]
       [:vector [:vector schema/NsName]]])

(m/=> partition-waves
      [:=> [:cat schema/WeightedNsAdjacency] schema/WaveResult])
