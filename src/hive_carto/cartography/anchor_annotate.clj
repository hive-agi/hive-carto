;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.anchor-annotate
  "Folds anchored memory into carto responses.

   `decorate` attaches a `:memory-anchors` key to a map result when the
   IMemoryAnchors port has a registered provider and that provider answers
   within `deadline-ms`. In every other case it returns its argument by
   identity: no provider, no targets, empty answer, breaker open, deadline
   exceeded, or any thrown exception.

   `*carto-call*` carries the command and params of the carto invocation in
   flight; callers bind it, this ns only reads it.

   Leaf: requires no other carto namespace."
  (:require [clojure.string :as str]
            [hive-contracts.registry :as contracts]
            [hive-spi.log.ports :as log]))

(def ^:dynamic *carto-call*
  "{:command str :params map} for the carto invocation in flight, or nil."
  nil)

(def deadline-ms
  "Hard wall-clock budget for one provider round trip."
  25)

(def breaker-threshold
  "Consecutive provider failures that open the breaker."
  3)

(def breaker-cooldown-ms
  "How long the breaker stays open once tripped."
  60000)

(def max-targets
  "Cap on targets sent in one query."
  32)

(defonce ^:private breaker
  (atom {:failures 0 :open-until 0}))

(defn breaker-state
  "Current breaker state. Introspection only."
  []
  @breaker)

(defn reset-breaker!
  "Close the breaker and clear the failure count."
  []
  (reset! breaker {:failures 0 :open-until 0})
  nil)

(defn- open?
  []
  (< (System/currentTimeMillis) (:open-until @breaker 0)))

(defn- record-failure!
  []
  (swap! breaker
         (fn [{:keys [failures] :as st}]
           (let [n (inc (or failures 0))]
             (if (>= n breaker-threshold)
               (do (log/warn "anchor-annotate: breaker open for" breaker-cooldown-ms "ms")
                   {:failures 0 :open-until (+ (System/currentTimeMillis) breaker-cooldown-ms)})
               (assoc st :failures n))))))

(defn- record-success!
  []
  (swap! breaker assoc :failures 0))

(def ^:private target-param-keys
  "Params that address code. Iteration order fixes the order of the targets."
  [:qn :file :file_path :file-path :path :paths :files
   :ns :namespace :function :symbol])

(defn- target-strings
  "Every non-blank string reachable from `target-param-keys` in `params`,
   flattening the collection-valued ones."
  [params]
  (when (map? params)
    (into []
          (comp (mapcat (fn [k] (let [v (get params k)]
                                  (cond (string? v) [v]
                                        (coll? v) (filter string? v)
                                        :else nil))))
                (remove str/blank?)
                (distinct)
                (take max-targets))
          target-param-keys)))

(defn targets-for
  "Targets derived from a carto call map. Empty when nothing is addressable."
  [call]
  (or (some-> call :params target-strings) []))

(defn- query!
  "Ask the provider for `targets`, bounded by `deadline-ms`.
   Returns the anchors map, or nil on timeout, error, or empty answer."
  [targets scope]
  (let [fut (future (contracts/anchors-for {:targets targets :scope scope}))]
    (try
      (let [res (deref fut deadline-ms ::timeout)]
        (cond
          (= ::timeout res) (do (future-cancel fut) (record-failure!) nil)
          :else (let [anchors (:anchors res)]
                  (record-success!)
                  (when (seq anchors) anchors))))
      (catch Exception e
        (record-failure!)
        (log/debug "anchor-annotate: provider failed:" (.getMessage e))
        nil))))

(defn decorate
  "`data` with `:memory-anchors` attached, or `data` unchanged.

   Unchanged whenever the port is unregistered, `data` is not a map, the call
   yields no targets, the breaker is open, or the provider does not answer
   within `deadline-ms`."
  [data]
  (if-not (and (map? data)
               (not (open?))
               (contracts/registered? :IMemoryAnchors))
    data
    (try
      (let [call *carto-call*
            targets (targets-for call)]
        (if-not (seq targets)
          data
          (if-let [anchors (query! targets (get-in call [:params :scope]))]
            (assoc data :memory-anchors anchors)
            data)))
      (catch Exception e
        (record-failure!)
        (log/debug "anchor-annotate: decorate failed:" (.getMessage e))
        data))))
