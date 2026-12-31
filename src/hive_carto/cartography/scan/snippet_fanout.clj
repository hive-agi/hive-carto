;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.snippet-fanout
  "Boundary for the KG pass's per-namespace callee snippet-id queries (card
   [CWF-3] 20261217155746-299de49d): the K narrow vector-store reads run
   concurrently (hive-weave bounded-pmap, virtual threads where the JVM has
   them) behind ONE process-wide hive-weave gate on the vector store, so the
   pass waits about one round trip instead of K and no burst of passes can
   flood the store. The gate's permits come from CartoConfig
   :snippet-query-concurrency (env CARTO_SNIPPET_QUERY_CONCURRENCY, default 8).

   `fan-out` is the value `snippet-index/resolve-existing-snippet-ids*` takes
   as :fan-out; a test passes its own gate."
  (:require [hive-carto.cartography.config :as carto-config]
            [hive-dsl.result :as r]
            [hive-spi.log.ports :as log]
            [hive-weave.gate :as gate]
            [hive-weave.parallel :as par]))

(def default-concurrency
  "Permits when the config cannot be read."
  8)

(def ^:private query-timeout-ms
  "Per-namespace query budget inside the fan-out; a miss resolves nothing for
   that namespace, as a failed query did before."
  30000)

(defn configured-concurrency
  "CartoConfig :snippet-query-concurrency, at least 1, else
   `default-concurrency`."
  []
  (let [res (r/rescue nil (carto-config/resolve-cartography-config))
        n   (when (and res (r/ok? res)) (get-in res [:ok :snippet-query-concurrency]))]
    (if (and (int? n) (pos? n)) n default-concurrency)))

(defonce ^:private store-gate
  (delay (gate/gate {:name       "carto-vector-snippet-ids"
                     :permits    (configured-concurrency)
                     :timeout-ms query-timeout-ms})))

(defn gated-fan-out
  "(fn [f coll]) running `f` over `coll` concurrently, each call under a
   permit of `g`, at most (:permits g) at once, answering results in `coll`
   order. A call that times out, throws or cannot take a permit answers nil
   and is logged once."
  [g]
  (fn [f coll]
    (par/bounded-pmap {:concurrency (:permits g) :timeout-ms query-timeout-ms}
                      ;; hive-weave's pool does not convey bindings; the KG
                      ;; pass's flags (scope-roots) must reach the query.
                      (bound-fn [x]
                        (let [res (gate/gate-run g #(f x))]
                          (if (r/ok? res)
                            (:ok res)
                            (do (log/warn "snippet-id query failed:" (pr-str (:error res)))
                                nil))))
                      coll)))

(defn fan-out
  "`gated-fan-out` over the process-wide vector-store gate."
  [f coll]
  ((gated-fan-out @store-gate) f coll))
