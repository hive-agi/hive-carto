;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.mutation-runner
  "Saga-style runner for Carto mutating operations."
  (:require [clojure.string :as str]
            [hive-carto.carto-editing.bridges :as bridges]
            [hive-carto.cartography.handlers.core :as core]))

(defprotocol ICartoMutationSync
  (sync! [this request]
    "Run a Carto sync request.")
  (sync-error [this response]
    "Return an error message from a sync response, or nil."))

(defprotocol IMutationEventSink
  (publish! [this event]
    "Publish a mutation lifecycle event."))

(defprotocol ICartoMutationOperation
  (execute-op! [this]
    "Apply or preview the mutation operation.")
  (changed-paths [this result]
    "Return filesystem paths changed by result."))

(defprotocol IMutationSyncPolicy
  (post-sync-paths [this context result]
    "Return paths that require post-write sync."))

(defn response-error
  [response]
  (when (and (= "text" (:type response))
             (string? (:text response))
             (str/includes? (:text response) "\"error\""))
    (:text response)))

(defrecord HandlerSyncPort [sync-fn]
  ICartoMutationSync
  (sync! [_ request]
    (sync-fn request))
  (sync-error [_ response]
    (response-error response)))

(defrecord DispatchEventSink [dispatch!]
  IMutationEventSink
  (publish! [_ event]
    (dispatch! event)))

(defrecord FunctionMutationOperation [execute! changed-paths-fn]
  ICartoMutationOperation
  (execute-op! [_]
    (execute!))
  (changed-paths [_ result]
    (changed-paths-fn result)))

(defrecord DefaultMutationSyncPolicy []
  IMutationSyncPolicy
  (post-sync-paths [_ context result]
    (when-not (:preview? context)
      (changed-paths (:operation-port context) result))))

(defn- mutation-context
  [params operation-port]
  {:operation (:operation params)
   :scope (:scope params)
   :preview? (boolean (:preview? params))
   :operation-port operation-port})

(defn- mutation-components
  [{:keys [sync-port event-sink operation-port sync-policy
           sync-fn dispatch! execute! changed-paths-fn]
    :as params}]
  (let [operation-port (or operation-port
                           (->FunctionMutationOperation
                            execute!
                            (or changed-paths-fn #(-> % :ok :changed-files))))]
    {:sync-port (or sync-port
                    (->HandlerSyncPort (or sync-fn core/handle-sync)))
     :event-sink (or event-sink
                     (->DispatchEventSink (or dispatch! bridges/dispatch-event!)))
     :operation-port operation-port
     :sync-policy (or sync-policy (->DefaultMutationSyncPolicy))
     :context (mutation-context params operation-port)}))

(defn- emit-stage!
  [event-sink context stage payload]
  (publish! event-sink
            [:carto/mutation
             (merge (select-keys context [:operation :scope :preview?])
                    {:stage stage}
                    payload)]))

(defn- fail
  [event-sink context stage message payload]
  (emit-stage! event-sink context :carto.mutation/failed
               (merge {:failed-stage stage
                       :error message}
                      payload))
  {:error message
   :stage stage})

(defn- normalize-paths
  [paths]
  (vec (distinct (remove str/blank? (or paths [])))))

(defn- preflight-sync!
  [{:keys [sync-port event-sink context] :as components}]
  (emit-stage! event-sink context :carto.mutation/preflight-sync {})
  (let [response (sync! sync-port {:scope (:scope context)})]
    (if-let [error (sync-error sync-port response)]
      (fail event-sink context :carto.mutation/preflight-sync error {})
      {:ok components})))

(defn- apply-mutation!
  [{:keys [operation-port event-sink context] :as components}]
  (emit-stage! event-sink context :carto.mutation/apply {})
  (let [result (execute-op! operation-port)]
    (if-let [error (:error result)]
      (fail event-sink context :carto.mutation/apply error {})
      {:ok (assoc components :result result)})))

(defn- post-sync!
  [{:keys [sync-port event-sink sync-policy context result] :as components}]
  (let [paths (normalize-paths (post-sync-paths sync-policy context result))
        response (when (seq paths)
                   (emit-stage! event-sink context :carto.mutation/post-sync
                                {:paths paths})
                   (sync! sync-port {:scope (:scope context) :paths paths}))]
    (if-let [error (sync-error sync-port response)]
      (fail event-sink context :carto.mutation/post-sync error {:paths paths})
      {:ok (assoc components
                  :paths paths
                  :sync {:preflight true
                         :post-write (boolean response)})})))

(defn- complete-mutation!
  [{:keys [event-sink context result paths sync]}]
  (emit-stage! event-sink context :carto.mutation/succeeded
               {:paths paths :sync sync})
  {:ok (assoc (:ok result) :sync sync)})

(defn- run-stages
  [initial-state stages]
  (reduce (fn [stage-result stage]
            (if (:error stage-result)
              (reduced stage-result)
              (stage (:ok stage-result))))
          {:ok initial-state}
          stages))

(def ^:private mutation-stages
  [preflight-sync!
   apply-mutation!
   post-sync!
   complete-mutation!])

(defn run-mutation!
  [params]
  (run-stages (mutation-components params) mutation-stages))