;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.query.ns-dag
  "Namespace-level dependency DAG: topological layers, cycles, fan-in and
   fan-out over an ns :require adjacency `{from-ns [to-ns ..]}` (an edge
   from -> to means `from` requires `to`).

   Composes the existing pure leaves — relocate.core.wave/restrict-adjacency
   and find-cycles, structural.graph/tiers-from-adjacency (Tarjan SCC +
   tiering). Layer 0 requires nothing inside the set; a layer-N namespace
   requires only layers below N. A cycle condenses into one layer and is
   also listed under :cycles. Pure. No IO."
  (:require [clojure.string :as str]
            [hive-carto.relocate.core.wave :as wave]
            [hive-carto.structural.graph :as graph]))

(defn- in-prefix?
  "True when `ns-name` is `prefix` itself or lies under `prefix.` — a blank
   prefix keeps everything."
  [prefix ns-name]
  (or (str/blank? prefix)
      (= ns-name prefix)
      (str/starts-with? ns-name (str prefix "."))))

(defn- weighted
  "{from [to ..]} -> {from {to 1}}, with every endpoint present as a key."
  [deps]
  (let [nodes (into (set (keys deps)) cat (vals deps))]
    (into {}
          (map (fn [n] [n (into {} (map (fn [to] [to 1])) (get deps n))]))
          nodes)))

(defn ns-dag
  "Pure. `deps` = {from-ns [to-ns ..]}; `prefix` (nil or blank = all) keeps
   only namespaces equal to or under it, and only edges between kept ones.
   Returns {:layers [[ns ..] ..] :cycles [[ns ..] ..]
            :fan-in {ns n} :fan-out {ns n} :ns-count n}
   with every vector sorted, so the answer is deterministic."
  [deps prefix]
  (let [w-adj  (weighted (update-vals deps #(map str %)))
        kept   (into #{} (filter #(in-prefix? (str prefix) %)) (keys w-adj))
        adj    (wave/restrict-adjacency w-adj kept)
        tiers  (graph/tiers-from-adjacency adj)
        layers (->> (group-by val tiers)
                    (sort-by key)
                    (mapv (fn [[_ es]] (vec (sort (map key es))))))
        fan-in (reduce (fn [m to] (update m to inc))
                       (zipmap (keys adj) (repeat 0))
                       (mapcat keys (vals adj)))]
    {:layers   layers
     :cycles   (wave/find-cycles adj)
     :fan-in   (into (sorted-map) fan-in)
     :fan-out  (into (sorted-map) (update-vals adj count))
     :ns-count (count adj)}))
