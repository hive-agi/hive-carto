;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.multi-ops
  "Boundary of the carto batch subsystem: batch params in, ONE MCP text result
   out. The only layer that knows the wire exists.

   Strata beneath it, each with one reason to change:

     multi.ports      protocols only - ICommandDispatcher, IBatchStrategy
     multi.schema     malli value objects (OpSpec, NormalizedOp, OpRow, Report)
     multi.op         op grammar; spellings are an OPEN registry + multimethod
     multi.ref        ref grammar; an ordered IRefRule chain
     multi.envelope   MCP envelope decode
     multi.step       one op -> one row (total; a throw becomes a failed row)
     multi.strategy   IBatchStrategy records + an OPEN registry
     multi.pipeline   pure orchestration -> Result<BatchReport>

   The host composes the dispatcher; this namespace names no handler."
  (:require [hive-dsl.result :as r]
            [hive-carto.cartography.handlers.common :as common]
            [hive-carto.cartography.handlers.multi.pipeline :as pipeline]
            [hive-carto.cartography.handlers.multi.ports :as ports]))

;; =============================================================================
;; Dispatcher adapter
;; =============================================================================

(defrecord FnDispatcher [dispatch-fn resolve-fn mutating-fn]
  ports/ICommandDispatcher
  (dispatch [_ params] (dispatch-fn params))
  (canonical [_ command] (resolve-fn command))
  (mutating? [_ command] (boolean (mutating-fn command))))

(defn fn-dispatcher
  "Adapt `{:dispatch :resolve :mutating?}` to ICommandDispatcher. The
   composition root and test doubles both build their dispatcher this way."
  [{:keys [dispatch resolve mutating?]}]
  (->FnDispatcher dispatch resolve mutating?))

(defn- as-dispatcher
  "Accept either an ICommandDispatcher or the three-fn map."
  [deps]
  (if (satisfies? ports/ICommandDispatcher deps)
    deps
    (fn-dispatcher deps)))

;; =============================================================================
;; Boundary
;; =============================================================================

(defn- error->result
  "Render a pipeline error Result as an MCP error, preserving its category and
   whatever detail keys it carried."
  [result]
  (common/error-result
   (or (:message result) (str (:error result)))
   (-> result (dissoc :error :message) (assoc :category (:error result)))))

(defn run
  "Execute a carto batch and answer with one MCP text result.

   `deps` is an ICommandDispatcher (or the three-fn map `fn-dispatcher`
   adapts); `params` is the batch request - :ops plus shared defaults."
  [deps params]
  (let [result (pipeline/run (as-dispatcher deps) params)]
    (if (r/err? result)
      (error->result result)
      (common/text-result (:ok result)))))
