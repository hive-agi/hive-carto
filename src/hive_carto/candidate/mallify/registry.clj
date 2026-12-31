;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.candidate.mallify.registry
  "OCP seam for workload STRATEGIES: name -> builder, so a new way of
   exercising targets is a registration rather than an edit here.

   A caller (the MCP surface among them) names a strategy as data; the
   builder turns a request map into an `IWorkload`. An unregistered name is a
   typed refusal carrying what IS registered, never a silent no-op."
  (:require [hive-carto.candidate.mallify.workload :as workload]
            [hive-dsl.result :as r]
            [malli.core :as m]))

(defonce ^:private builders (atom {}))

(defn register!
  "Register `builder` (request-map -> Result<IWorkload>) under `strategy`.
   Last registration wins; returns the strategy."
  [strategy builder]
  (swap! builders assoc strategy builder)
  strategy)

(defn deregister!
  [strategy]
  (swap! builders dissoc strategy)
  strategy)

(defn registered
  "Registered strategy names, sorted."
  []
  (vec (sort (keys @builders))))

(defn build
  "Build the workload `req` names under `:strategy`.
   Result<IWorkload>, or a typed refusal naming the registered strategies."
  [{:keys [strategy] :as req}]
  (if-let [builder (get @builders strategy)]
    (r/rescue (r/err :mallify/workload-builder-threw {:strategy strategy})
      (builder req))
    (r/err :mallify/unknown-workload {:strategy strategy
                                      :registered (registered)})))

(defn- none-builder
  "The honest zero: a workload that runs nothing, so every target abstains on
   :no-calls. Makes the selection + purity gate inspectable without invoking
   the codebase."
  [_req]
  (r/ok (workload/explicit-workload (fn [] nil))))

(register! "none" none-builder)

(m/=> registered [:=> [:cat] [:vector :string]])
(m/=> build [:=> [:cat :map] :map])
