;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.candidate.projection
  "Projection of certified transitions onto scored layouts.

   A path pairs ONE admitted Action Algebra edge with ONE projectable layout:
   the edge carries the transition's certificate and its observed target world,
   the layout carries the predicted objectives and the migration cost. The
   binding is declared in `:path/value`, and the preview's own binding check
   refuses any path whose two halves disagree."
  (:require [hive-carto.candidate.observe :as observe]
            [hive-carto.candidate.pareto :as pareto]
            [hive-carto.candidate.preview :as preview]
            [hive-dsl.result :as r]
            [hive-carto.candidate.chaining :as chaining]
            [hive-carto.candidate.partition :as partition]))

(defn layout-migration-cost
  "Migration cost the layout's inert split projection reported."
  [evaluated]
  (get-in evaluated [:preview/layout :partition/projection
                     :projection/migration-cost]))

(defn realizing-edge
  "The admitted edge that realizes this evaluated layout, or nil when none of
   them does.

   Edges are ordered by `:edge/id` so the pairing is a function of WHAT the
   edge does, never of where it happened to land in the enumeration."
  [evaluated edges]
  (->> edges
       (filter #(partition/realizes? (:preview/layout evaluated)
                                     (:edge/action %)))
       (sort-by :edge/id)
       first))

(defn project-one-path
  "One certified transition, bound to one projectable layout."
  [source-world evaluated edge]
  (let [projected (:preview/evaluation evaluated)
        target (:edge/target edge)]
    (pareto/make-candidate-path
     {:source source-world
      :target target
      :edges [edge]
      :baseline (:objective/baseline projected)
      :objectives (observe/rebind-metric-sources
                   target (:objective/vector projected))
      :migration-cost (layout-migration-cost evaluated)
      :value {:preview/partition-id
              (get-in evaluated [:preview/layout :partition/id])}})))

(defn path-expansion
  "Expander for the projected paths.

   With an edge source, a path is extended by edges observed to depart from the
   world it already reached. Without one, the projection offers no extension:
   the frontier it defines is exactly the initial paths."
  [edge-source]
  (if (nil? edge-source)
    (r/ok (fn [_] (r/ok {:expansion/accepted [] :expansion/rejected []})))
    (chaining/path-expander edge-source)))

(defrecord EnumeratedPathProjector [edge-source]
  preview/IPreviewPathProjector
  (project-paths [_ {:preview/keys [goal enumeration evaluations]}]
    (let [source-world (:preview/world goal)
          layouts (into []
                        (remove #(get-in % [:preview/layout
                                            :partition/baseline?]))
                        evaluations)
          edges (vec (:enumeration/accepted enumeration))
          pairs (into []
                      (keep (fn [evaluated]
                              (when-let [edge (realizing-edge evaluated edges)]
                                [evaluated edge])))
                      layouts)
          paths (into []
                      (keep (fn [[evaluated edge]]
                              (let [result (project-one-path
                                            source-world evaluated edge)]
                                (when (r/ok? result) (:ok result)))))
                      pairs)]
      (if (empty? paths)
        (r/err :projection/no-projectable-paths
               {:layouts (count layouts)
                :edges (count edges)
                :unrealized (- (count layouts) (count pairs))})
        (r/let-ok [expand (path-expansion edge-source)]
          (r/ok {:path-projection/initial paths
                 :path-projection/expand expand}))))))
