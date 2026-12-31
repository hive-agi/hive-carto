;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.candidate.chaining
  "Extension of an admitted path by one further certified edge.

   A path realizes ONE layout: its baseline, objectives and migration cost are
   that layout's prediction and stay fixed as the path grows. What advances is
   the edge chain and the observed target world. A further edge is admissible
   only if it departs from the world the parent has ALREADY been observed to
   reach; an edge from any other world is refused, never re-based.

   Stratified: pure extension and batch projection, then the port that supplies
   the next edges, then the expander the Pareto path search drives."
  (:require [hive-carto.candidate.certified-action :as certified]
            [hive-carto.candidate.observe :as observe]
            [hive-carto.candidate.pareto :as pareto]
            [hive-dsl.result :as r]))

;;; ---------------------------------------------------------------------------
;;; L0 — pure extension
;;; ---------------------------------------------------------------------------

(defn edge-qns
  "Qualified names the path's edges have already acted on."
  [path]
  (into #{}
        (keep #(let [qn (get-in % [:edge/action :qn])]
                 (when (and (string? qn) (seq qn)) qn)))
        (:path/edges path)))

(defn discontinuity
  "Why `edge` may not extend `path`, or nil."
  [path edge]
  (cond
    (not (certified/certified-action? edge))
    :chaining/uncertified-edge

    (not= (get-in path [:path/target :world/hash])
          (get-in edge [:edge/source :world/hash]))
    :chaining/edge-not-from-path-target

    (contains? (edge-qns path) (get-in edge [:edge/action :qn]))
    :chaining/qn-already-acted-on

    :else nil))

(defn extend-path
  "Parent path plus one further edge, still bound to the parent's layout.

   The prediction is inherited unchanged; only the chain and the observed
   target advance. Metric sources are rebound to the new target so no metric is
   reported against a world it was not measured on."
  [parent edge]
  (if-let [error (discontinuity parent edge)]
    (r/err error
           {:path-id (:path/id parent)
            :edge-id (:edge/id edge)})
    (let [target (:edge/target edge)]
      (pareto/make-candidate-path
       {:source (:path/source parent)
        :target target
        :edges (conj (:path/edges parent) edge)
        :baseline (:path/baseline parent)
        :objectives (observe/rebind-metric-sources
                     target (:path/objectives parent))
        :migration-cost (:path/migration-cost parent)
        :value (:path/value parent)}))))

(defn expansion-batch
  "Project extension attempts into one PathExpansionBatch. A refused extension
   is retained as a typed rejection; it never silently disappears."
  [parent edges]
  (reduce
   (fn [batch edge]
     (let [result (extend-path parent edge)]
       (if (r/ok? result)
         (update batch :expansion/accepted conj (:ok result))
         (update batch :expansion/rejected conj
                 {:rejection/stage :chaining
                  :rejection/error (:error result)
                  :rejection/path-id (:path/id parent)
                  :rejection/detail {:edge-id (:edge/id edge)}}))))
   {:expansion/accepted [] :expansion/rejected []}
   edges))

;;; ---------------------------------------------------------------------------
;;; L1 — port
;;; ---------------------------------------------------------------------------

(defprotocol INextEdgeSource
  (next-edges
    [source path]
    "Result<sequential-of-CertifiedAction> departing from `path`'s observed
     target world. An exhausted path yields an empty sequence, not an error."))

(defrecord FnNextEdgeSource [edges-fn]
  INextEdgeSource
  (next-edges [_ path] (edges-fn path)))

(defn fn-next-edge-source
  [f]
  (if (ifn? f)
    (r/ok (->FnNextEdgeSource f))
    (r/err :chaining/invalid-edge-source {:value f})))

;;; ---------------------------------------------------------------------------
;;; L2 — expander
;;; ---------------------------------------------------------------------------

(defn- edges-result
  [source path]
  (let [returned (r/rescue
                  (r/err :chaining/edge-source-threw
                         {:path-id (:path/id path)})
                  (next-edges source path))]
    (cond
      (r/err? returned) returned

      (not (r/ok? returned))
      (r/err :chaining/non-result-edge-source {:returned returned})

      (not (sequential? (:ok returned)))
      (r/err :chaining/non-sequential-edges {:returned (:ok returned)})

      :else returned)))

(defn path-expander
  "Expander for `pareto/search-candidate-paths`. Asks the source for edges that
   depart from this path's observed target, and extends the path by each."
  [source]
  (if-not (satisfies? INextEdgeSource source)
    (r/err :chaining/invalid-edge-source {:source source})
    (r/ok
     (fn [parent]
       (r/let-ok [edges (edges-result source parent)]
         (r/ok (expansion-batch parent (vec edges))))))))
