;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.structural.graph
  "Pure graph algorithms over a dependency graph — the shared leaf: Tarjan
   strongly-connected components and longest-path-to-sink tiering.

   `find-sccs` takes UNWEIGHTED adjacency `{node [node ...]}`;
   `tiers-from-adjacency` takes WEIGHTED adjacency `{from {to weight}}`.
   An edge `from -> to` means `from` depends on `to`; a sink is tier 0.

     find-sccs             {node [node ...]}   -> [[node ...] ...]
     tiers-from-adjacency  {from {to weight}}  -> {node tier-int}

   Pure. No IO."
  (:require [malli.core :as m]
            [hive-carto.relocate.core.schema :as schema]))

;; ---------------------------------------------------------------------------
;; Tarjan strongly-connected components
;; ---------------------------------------------------------------------------

(defn find-sccs
  "Tarjan's SCC algorithm. `adj` is `{node [node ...]}`. Returns a vector of
   SCC vectors (singletons included). Order within an SCC is reverse-DFS-finish
   order; across SCCs is reverse topological. Recursion depth is bounded by the
   longest acyclic path in `adj`."
  [adj]
  (let [nodes (into #{} (concat (keys adj) (mapcat val adj)))
        state (atom {:index 0 :stack () :on-stack #{}
                     :indices {} :lowlinks {} :sccs []})]
    (letfn [(strong-connect [v]
              (swap! state
                     (fn [s]
                       (-> s
                           (assoc-in [:indices v] (:index s))
                           (assoc-in [:lowlinks v] (:index s))
                           (update :index inc)
                           (update :stack conj v)
                           (update :on-stack conj v))))
              (doseq [w (get adj v ())]
                (cond
                  (not (contains? (:indices @state) w))
                  (do (strong-connect w)
                      (swap! state update-in [:lowlinks v]
                             min (get-in @state [:lowlinks w])))
                  (contains? (:on-stack @state) w)
                  (swap! state update-in [:lowlinks v]
                         min (get-in @state [:indices w]))))
              (when (= (get-in @state [:lowlinks v])
                       (get-in @state [:indices v]))
                (let [scc (loop [acc []]
                            (let [w (peek (:stack @state))]
                              (swap! state
                                     #(-> %
                                          (update :stack pop)
                                          (update :on-stack disj w)))
                              (if (= w v)
                                (conj acc w)
                                (recur (conj acc w)))))]
                  (swap! state update :sccs conj scc))))]
      (doseq [v nodes]
        (when-not (contains? (:indices @state) v)
          (strong-connect v)))
      (:sccs @state))))

;; ---------------------------------------------------------------------------
;; DAG condensation + longest-path tiering
;; ---------------------------------------------------------------------------

(defn- condense
  "Condense weighted ns-adjacency `{from {to w}}` + its SCC partition into a
   DAG over SCC ids. Returns `{:ns->scc {ns id} :scc-adj {id #{id}}}`. Every
   SCC id is a key in `:scc-adj` (sinks map to `#{}`)."
  [w-adj sccs]
  (let [ns->scc (into {} (mapcat (fn [i scc] (map (fn [n] [n i]) scc))
                                 (range) sccs))
        scc-adj (reduce
                 (fn [acc [from tos]]
                   (let [fs (ns->scc from)]
                     (reduce (fn [a to]
                               (let [ts (ns->scc to)]
                                 (if (or (nil? ts) (= fs ts))
                                   a
                                   (update a fs (fnil conj #{}) ts))))
                             acc (keys tos))))
                 (zipmap (vals ns->scc) (repeat #{}))
                 w-adj)]
    {:ns->scc ns->scc :scc-adj scc-adj}))

(defn- scc-tiers
  "Longest-path-to-sink depth per SCC id over the condensed DAG. The `seen`
   guard tolerates a stray back-edge without looping."
  [scc-adj]
  (let [memo (atom {})]
    (letfn [(depth [n seen]
              (or (@memo n)
                  (let [outs (remove seen (get scc-adj n #{}))
                        d    (if (empty? outs)
                               0
                               (inc (reduce max 0 (map #(depth % (conj seen n)) outs))))]
                    (swap! memo assoc n d)
                    d)))]
      (into {} (map (fn [n] [n (depth n #{})])) (keys scc-adj)))))

(defn tiers-from-adjacency
  "Weighted ns-adjacency `{from {to w}}` -> `{ns tier-int}` (lower = more inner
   / more stable). Dependency cycles condense to one tier via Tarjan SCC."
  [w-adj]
  (let [unweighted (into {} (map (fn [[k v]] [k (vec (keys v))])) w-adj)
        sccs       (find-sccs unweighted)
        {:keys [ns->scc scc-adj]} (condense w-adj sccs)
        scc->tier  (scc-tiers scc-adj)]
    (into {} (map (fn [[ns scc]] [ns (scc->tier scc)])) ns->scc)))

;; ---------------------------------------------------------------------------
;; contracts
;; ---------------------------------------------------------------------------

(m/=> find-sccs
      [:=> [:cat schema/NsAdjacency]
       [:vector [:vector schema/NsName]]])

(m/=> tiers-from-adjacency
      [:=> [:cat schema/WeightedNsAdjacency]
       [:map-of schema/NsName [:int {:min 0}]]])
