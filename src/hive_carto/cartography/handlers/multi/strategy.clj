;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.multi.strategy
  "IBatchStrategy implementations and their registry.

   Two ship: `:sequential`, which admits every batch and is the baseline a
   refusal falls back to, and `:parallel`, which admits only a read-only,
   ref-free batch. The registry is OPEN - `register!` adds a strategy with no
   edit to the pipeline."
  (:require [clojure.string :as str]
            [hive-carto.cartography.handlers.common :as common]
            [hive-carto.cartography.handlers.multi.ports :as ports
             :refer [IBatchStrategy]]
            [hive-carto.cartography.handlers.multi.ref :as ref]
            [hive-carto.cartography.handlers.multi.step :as step]))

;; =============================================================================
;; :sequential — the baseline
;; =============================================================================

(defrecord SequentialStrategy [stop-on-error?]
  IBatchStrategy
  (strategy-id [_] :sequential)
  (admits? [_ _ops _dispatcher] nil)
  (execute [_ dispatcher shared ops]
    (loop [[op & more] ops, i 0, acc []]
      (if-not op
        {:results acc}
        (let [row (step/run-one dispatcher shared op i acc)
              acc (conj acc row)]
          (if (and stop-on-error? (not (:ok? row)))
            {:results acc :stopped-after i}
            (recur more (inc i) acc)))))))

;; =============================================================================
;; :parallel — admissible only for a read-only, ref-free batch
;; =============================================================================

(defn- mutating-ops
  [ops dispatcher]
  (distinct (keep (fn [{:keys [canonical]}]
                    (when (ports/mutating? dispatcher canonical) canonical))
                  ops)))

(def default-op-timeout-ms
  "Per-op bound for the :parallel strategy. Matches the 120 s carto command
   bound, so a cold detector run is not cut shorter in a batch than alone."
  120000)

(defn fill-timed-out
  "Pure: replace each nil row (an op the bounded pool dropped at its timeout
   or on an uncaught Error) with an error OpRow naming the op and the bound."
  [rows ops timeout-ms]
  (mapv (fn [row i op]
          (or row
              {:i       i
               :command (:canonical op)
               :ok?     false
               :ms      timeout-ms
               :error   (str (:canonical op) " did not finish within "
                             timeout-ms " ms in the parallel batch, or threw an "
                             "Error the op layer does not catch. Raise "
                             ":op-timeout-ms or run it alone.")}))
        rows (range) ops))

(defrecord ParallelStrategy [concurrency op-timeout-ms]
  IBatchStrategy
  (strategy-id [_] :parallel)
  (admits? [_ ops dispatcher]
    (let [writes (mutating-ops ops dispatcher)]
      (cond
        (seq writes)
        (str "parallel is refused for a batch containing a mutating command ("
             (str/join ", " writes)
             "). Order is load-bearing for a write; this batch ran sequentially.")

        (some #(ref/any-ref? (:params %)) ops)
        (str "parallel is refused for a batch using refs - a ref names an "
             "EARLIER op's result. This batch ran sequentially."))))
  (execute [_ dispatcher shared ops]
    (let [bounded (common/try-resolve 'hive-weave.parallel/bounded-pmap)
          f       (fn [[i op]] (step/run-one dispatcher shared op i []))
          indexed (vec (map-indexed vector ops))]
      (if bounded
        {:results (fill-timed-out
                   (vec (bounded {:concurrency concurrency :timeout-ms op-timeout-ms}
                                 f indexed))
                   ops op-timeout-ms)}
        {:results  (mapv f indexed)
         :degraded (str "hive-weave.parallel/bounded-pmap is not resolvable in "
                        "this image - the batch ran sequentially.")}))))

;; =============================================================================
;; Registry (open set)
;; =============================================================================

(defonce ^:private registry (atom {}))

(defn register!
  "Register a factory for a strategy id. `factory` takes the batch params map
   and returns an IBatchStrategy. Returns the id."
  [id factory]
  (swap! registry assoc id factory)
  id)

(defn registered
  "Registered strategy ids, sorted."
  []
  (vec (sort (keys @registry))))

(defn build
  "Build the strategy `id` for `params`, or nil when no such id is registered."
  [id params]
  (when-let [factory (get @registry id)]
    (factory params)))

(register! :sequential (fn [params] (->SequentialStrategy (boolean (:stop-on-error? params)))))
(register! :parallel   (fn [params]
                         (->ParallelStrategy (or (:concurrency params) 4)
                                             (or (common/coerce-int (:op-timeout-ms params))
                                                 default-op-timeout-ms))))

;; =============================================================================
;; Selection
;; =============================================================================

(defn requested-id
  "The strategy id a caller asked for. `:strategy` names one directly;
   `parallel? true` is the legacy spelling of `:parallel`. Defaults to
   :sequential."
  [params]
  (let [named (:strategy params)]
    (cond
      (keyword? named) named
      (string? named)  (keyword (str/replace (str/trim named) #"^:" ""))
      (:parallel? params) :parallel
      :else :sequential)))

(defn select
  "Choose the strategy that will actually run `ops`.

   -> {:strategy s :id kw} and, when the requested one refused,
   `:refused prose` alongside the :sequential fallback. An unregistered id is
   a refusal naming what IS registered - never a silent downgrade."
  [params ops dispatcher]
  (let [id       (requested-id params)
        baseline (build :sequential params)]
    (if (= :sequential id)
      {:strategy baseline :id :sequential}
      (if-let [s (build id params)]
        (if-let [refusal (ports/admits? s ops dispatcher)]
          {:strategy baseline :id :sequential :refused refusal}
          {:strategy s :id id})
        {:strategy baseline :id :sequential
         :refused  (str "no strategy named " (pr-str id) " is registered. "
                        "Registered: " (pr-str (registered))
                        ". This batch ran sequentially.")}))))
