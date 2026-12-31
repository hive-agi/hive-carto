;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.query-embed
  "Query vectors for semantic search, embedded ONCE per distinct text.

   A multi-search over N scopes and Q queries used to hand the raw query text
   to the store N x Q times, and the store embedded it every time. Here each
   distinct (planner-shaped) query text is embedded once per call, through
   `embed-cache` (keyed by the SHA-256 of the text, so a repeated query costs
   no embed at all), behind a gate on the embedder, and the vector is handed
   to every scope's search as `:embedding`.

   The embedder is the host's INTERACTIVE port, `:embedding/embed-interactive`
   (one provider call in the caller's admission lane). Never the bulk port
   `:embedding/embed-batch`: that one runs in the :batch lane on purpose, so
   under write load a query would queue behind bulk chunks while holding a
   permit here. A host without the interactive port answers nil, and every
   store embeds its own query, as before.

   The vector space: the :carto store's own embedder (hive-qdrant
   `make-embedder`) resolves the `:carto-snippet` embed type, and the host
   port resolves the same type, so a vector from this namespace is one the
   store would have computed itself.

   Degrades, never fails: with no port installed, a failed embed, a
   miscounted answer, or an embed (permit wait plus provider call) that
   outlasts `*embed-timeout-ms*`, `vectors` answers {} and every search
   embeds its own query in the store.

   Knobs (CartoConfig): :query-embed-concurrency (env
   CARTO_QUERY_EMBED_CONCURRENCY, default 2) and :query-embed-timeout-ms (env
   CARTO_QUERY_EMBED_TIMEOUT_MS, default 5000)."
  (:require [hive-carto.cartography.config :as carto-config]
            [hive-carto.cartography.embed-cache :as embed-cache]
            [hive-carto.runtime.ports :as ports]
            [hive-weave.gate :as gate]
            [malli.core :as m]))

(def default-concurrency
  "Query embeds in flight from this process when the config cannot be read."
  2)

(def default-timeout-ms
  "Deadline on one query embed when the config cannot be read."
  5000)

(defn- port-embed
  "The host's interactive embedder for carto snippets:
   (fn [texts] -> vectors | nil). nil when the host has no
   :embedding/embed-interactive port; there is no fallback to the bulk port."
  [texts]
  (ports/invoke-or :embedding/embed-interactive nil :carto-snippet texts))

(def ^:dynamic *embed-fn*
  "(fn [texts] -> vectors, positionally) the query vectors come from. The
   port tests bind to a counting stub. The root is the var #'port-embed, so a
   reload of port-embed takes effect (hive-carto.runtime.var-seam-test)."
  #'port-embed)

(def ^:dynamic *embed-timeout-ms*
  "Deadline on one query embed, permit wait included; nil reads
   CartoConfig :query-embed-timeout-ms."
  nil)

(defonce ^{:doc "Gate on the embedder: at most :query-embed-concurrency query
   embeds in flight from this process, so a burst of searches cannot queue the
   provider behind itself. The permit is held until the provider answers,
   even when the caller has stopped waiting."}
  embed-gate
  (delay (gate/gate {:permits    (carto-config/pos-int-setting
                                  :query-embed-concurrency default-concurrency)
                     :timeout-ms (carto-config/pos-int-setting
                                  :query-embed-timeout-ms default-timeout-ms)
                     :name       "carto-query-embed"})))

(defn- timeout-ms []
  (or *embed-timeout-ms*
      (carto-config/pos-int-setting :query-embed-timeout-ms default-timeout-ms)))

(defn embed-within
  "Run `(embed-fn texts)` under a permit of gate `g`, waiting at most
   `deadline-ms` for permit and answer together. Answers the vectors, or nil
   on a timeout or a failure. The call runs on its own thread (bindings
   conveyed, so the caller's admission lane goes with it) and keeps its
   permit until it returns."
  [g deadline-ms embed-fn texts]
  (let [fut (future (gate/gate-run! g #(embed-fn texts)))
        res (try (deref fut deadline-ms ::timeout)
                 (catch Throwable _ ::failed))]
    (when (= ::timeout res) (future-cancel fut))
    (when-not (#{::timeout ::failed} res) res)))

(defn vectors
  "{text vector} for the distinct non-blank strings of `texts`, each embedded
   at most once (and not at all when `embed-cache` already holds it). {} when
   nothing can be embedded in time; a text missing from the answer is
   searched with the store's own embed."
  [texts]
  (let [ts (into [] (comp (filter string?) (remove #(= "" %)) (distinct)) texts)]
    (if (empty? ts)
      {}
      (let [g        @embed-gate
            deadline (timeout-ms)
            embed    *embed-fn*
            vs       (try
                       (embed-cache/embed-batch #(embed-within g deadline embed %) ts)
                       (catch Throwable _ nil))]
        (if (and (sequential? vs) (= (count vs) (count ts)) (every? seq vs))
          (zipmap ts (map vec vs))
          {})))))

(m/=> embed-within [:=> [:cat :any pos-int? ifn? [:sequential :string]] :any])
(m/=> vectors [:=> [:cat [:sequential :any]] [:map-of :string :any]])
