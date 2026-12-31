;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.suggest.core
  "Pure orchestration for carto suggest-extraction.

   Depends only on protocols (DIP); concrete impls register via defmethod in
   sibling namespaces (clusterers/*, scorers/*, rankers/*, namers/*). This ns
   MUST NOT require any concrete algorithm namespace — it selects impls purely
   through the `make-*` multimethod registries in `protocols`.

   Error translation
   -----------------
   Dispatch on an unregistered :type keyword raises IllegalArgumentException
   from the defmulti (no :default method is registered — that is deliberate,
   see protocols ns). Each `make-*` call is wrapped in try/catch; an IAE is
   translated into `{:error :unknown-algorithm :detail {:kind <k> :type <t>}}`.
   The `:kind` tracks which stage failed so callers (CLI / UI) can render a
   precise message, and `:type` echoes the offending keyword unchanged."
  (:require [hive-carto.artisan.carto.suggest.protocols :as p]
            [hive-carto.artisan.carto.suggest.graph :as g]
            [clojure.string :as str]
            [hive-spi.log.ports :as log]
            [hive-dsl.result :refer [guard]]))

;;; ============================================================================
;;; Impl instantiation (error-translating wrapper over make-* multimethods)
;;; ============================================================================

(defn- make-impl
  "Instantiate one protocol impl via the `make-fn` multimethod under `cfg`.

   On IllegalArgumentException (unregistered :type) returns a failure sentinel
   `{:error :unknown-algorithm :detail {:kind kind :type (:type cfg)}}` so the
   caller can short-circuit without throwing."
  [make-fn kind cfg]
  (guard IllegalArgumentException {:error :unknown-algorithm, :detail {:kind kind, :type (:type cfg)}}
    (make-fn cfg)))

(defn- impl-error?
  "True when `x` is a failure sentinel produced by `make-impl`."
  [x]
  (and (map? x) (= :unknown-algorithm (:error x))))

;;; ============================================================================
;;; Entry point
;;; ============================================================================

(defn suggest-extraction
  "Propose extraction candidates for an overgrown namespace.

   Params (all optional except :ns):
     :ns              string — source namespace to analyze
     :scope           project-id string (default \"hive-knowledge\")
     :clusterer       config map with :type keyword (default {:type :connected-components})
     :scorer          config map with :type keyword (default {:type :coupling-ratio})
     :ranker          config map with :type keyword (default {:type :simple-cohesion})
     :namer           config map with :type keyword (default {:type :role-token} —
                      prefix-first, then the cluster's shared role token)
     :clusterer-impl  pre-instantiated IGraphClusterer — bypasses multimethod
     :scorer-impl     pre-instantiated IClusterScorer  — bypasses multimethod
     :ranker-impl     pre-instantiated IClusterRanker  — bypasses multimethod
     :namer-impl      pre-instantiated INameSuggester  — bypasses multimethod
     :limit           int — max candidates returned (default 5)
     :min-size        int — minimum cluster size (default 3)
     :max-size        int — maximum cluster size (default 12)

   Precedence per stage: <kind>-impl > <kind> :type config > default.
   The -impl escape hatch lets tests `reify` a protocol and inject the
   instance directly, avoiding defmethod register/remove ceremony.

   NIL-tolerant on :limit/:min-size/:max-size: destructuring :or defaults
   only fire when a key is ABSENT, but the MCP handler always passes the
   keys (nil-valued when the caller omitted them) — without explicit
   nil-normalization the size knobs were dead and every clusterer ran
   unbounded (the 1-blob failure, an earlier bug report).

   Returns:
     On success: vec of {:qns #{qn} :metrics {...} :target-ns string}
     On unknown algo: {:error :unknown-algorithm :detail {:kind :clusterer/:scorer/... :type :x}}
     On missing ns:   {:error :missing-ns}"
  [{:keys [ns scope clusterer scorer ranker namer
           clusterer-impl scorer-impl ranker-impl namer-impl
           limit min-size max-size]
    :or   {scope     "hive-knowledge"
           clusterer {:type :connected-components}
           scorer    {:type :coupling-ratio}
           ranker    {:type :simple-cohesion}
           namer     {:type :role-token}}
    :as   _opts}]
  (cond
    (or (nil? ns) (not (string? ns)) (str/blank? ns))
    {:error :missing-ns}

    :else
    (let [scope       (or scope "hive-knowledge")
          clusterer   (or clusterer {:type :connected-components})
          scorer      (or scorer {:type :coupling-ratio})
          ranker      (or ranker {:type :simple-cohesion})
          namer       (or namer {:type :role-token})
          limit       (or limit 5)
          min-size    (or min-size 3)
          max-size    (or max-size 12)
          clusterer-i (or clusterer-impl
                          (make-impl p/make-clusterer :clusterer clusterer))
          scorer-i    (or scorer-impl
                          (make-impl p/make-scorer    :scorer    scorer))
          ranker-i    (or ranker-impl
                          (make-impl p/make-ranker    :ranker    ranker))
          namer-i     (or namer-impl
                          (make-impl p/make-namer     :namer     namer))
          first-error (some #(when (impl-error? %) %)
                            [clusterer-i scorer-i ranker-i namer-i])]
      (if first-error
        first-error
        (let [_      (log/debug "suggest-extraction: building graph"
                                {:ns ns :scope scope})
              graph  (g/build-intra-ns-graph ns scope)
              _      (log/debug "suggest-extraction: graph built"
                                {:nodes (count (:nodes graph))
                                 :edges (count (:edges graph))})
              copts  {:min-size min-size :max-size max-size}
              ropts  {:limit limit :min-size min-size :max-size max-size}
              clusters (p/cluster clusterer-i graph copts)
              _      (log/debug "suggest-extraction: clustered"
                                {:cluster-count (count clusters)})
              scored (into []
                           (map (fn [qns]
                                  {:qns     qns
                                   :metrics (p/score scorer-i qns graph)}))
                           clusters)
              ranked (p/rank ranker-i scored ropts)
              _      (log/debug "suggest-extraction: ranked"
                                {:ranked-count (count ranked)})
              ctx    {:source-ns ns :snippets []}]
          (into []
                (map (fn [{:keys [qns] :as entry}]
                       (assoc entry :target-ns (p/suggest-name namer-i qns ctx))))
                ranked))))))
