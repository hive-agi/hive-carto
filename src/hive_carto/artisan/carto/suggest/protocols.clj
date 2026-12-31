;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.suggest.protocols
  "Segregated protocols for carto suggest-extraction — pluggable clustering.

   Four single-purpose protocols (ISP) + four multimethod registries (OCP).
   Concrete implementations live in sibling namespaces and register themselves
   via defmethod. Core composition depends only on these abstractions (DIP).

   Reload-safety: every `defprotocol` is wrapped in a `defonce`-guarded
   `compare-and-set!` block, mirroring the pattern used by
   `hive-mcp.protocols.memory`. Re-evaluating this namespace MUST NOT mint
   fresh host-interface classes, because defrecord extenders compiled against
   the previous interface would silently fail `satisfies?` checks and blow up
   protocol dispatch on the next call. Each guard atom (`-i<Name>-defined?`)
   ensures the protocol form runs exactly once per JVM.")

;;; ============================================================================
;;; IGraphClusterer
;;; ============================================================================
;;;
;;; Reload-safe: see note on ns docstring.

(defonce ^:private -igraphclusterer-defined? (atom false))

(when (compare-and-set! -igraphclusterer-defined? false true)
  (defprotocol IGraphClusterer
    "Partition a qn dependency graph into candidate clusters.

     Inputs:
       graph — {:nodes #{qn-string}
                :edges #{[from-qn to-qn]}}
       opts  — {:min-size int   — reject clusters smaller than this
                :max-size int   — split or reject clusters larger than this
                ...}            — impl-specific tuning knobs

     Returns a seq of #{qn-string} sets; each set is one candidate cluster.
     Impls MAY return an empty seq but MUST NOT return nil."

    (cluster [this graph opts]
      "Run the clustering algorithm on `graph` under `opts`. Returns a seq of
       qn-string sets — one set per candidate cluster, best-first order not
       required (ranking is IClusterRanker's job).")))

;;; ============================================================================
;;; IClusterScorer
;;; ============================================================================
;;;
;;; Reload-safe: see note on ns docstring.

(defonce ^:private -iclusterscorer-defined? (atom false))

(when (compare-and-set! -iclusterscorer-defined? false true)
  (defprotocol IClusterScorer
    "Score a single candidate cluster against the full graph.

     The four core metrics are normalized to [0, 1]:
       :cohesion    — internal edge density (higher = tighter cluster)
       :coupling    — cross-boundary edge ratio (lower = cleaner cut)
       :conductance — conductance cut metric (lower = better separation)
       :size        — node count (raw int, not normalized)

     Impls MAY add extra keys (e.g. :modularity, :silhouette) but MUST
     include the four core keys so downstream rankers can compose."

    (score [this cluster graph]
      "Compute metrics for `cluster` (a #{qn-string}) in the context of
       `graph`. Returns a map with at minimum
       {:cohesion 0..1 :coupling 0..1 :conductance 0..1 :size int}.")))

;;; ============================================================================
;;; IClusterRanker
;;; ============================================================================
;;;
;;; Reload-safe: see note on ns docstring.

(defonce ^:private -iclusterranker-defined? (atom false))

(when (compare-and-set! -iclusterranker-defined? false true)
  (defprotocol IClusterRanker
    "Order scored clusters best-first for presentation to the user.

     Inputs:
       scored — seq of {:qns #{qn-string} :metrics {...}}
                (metrics is the map returned by IClusterScorer.score)
       opts   — {:limit int — cap returned seq length
                 ...}      — impl-specific weighting knobs

     Returns an ordered seq of the same shape as `scored`, best-first.
     Impls MUST preserve the input map shape (no enrichment here — add
     keys via a dedicated step if needed)."

    (rank [this scored opts]
      "Return `scored` re-ordered best-first under this ranker's policy,
       optionally truncated to :limit entries.")))

;;; ============================================================================
;;; INameSuggester
;;; ============================================================================
;;;
;;; Reload-safe: see note on ns docstring.

(defonce ^:private -inamesuggester-defined? (atom false))

(when (compare-and-set! -inamesuggester-defined? false true)
  (defprotocol INameSuggester
    "Propose a target namespace name for an extracted cluster.

     Inputs:
       qns — #{qn-string} — the cluster's qualified names
       ctx — {:source-ns string   — namespace the cluster is being pulled out of
              :snippets  seq      — snippet entries for the qns (for token mining)
              ...}                — impl-specific context (e.g. :kg-tags)

     Returns a string suitable as the last segment (or full path) of a
     Clojure namespace. Impls are responsible for their own sanitization —
     no kebab-casing / lowercasing is applied downstream."

    (suggest-name [this qns ctx]
      "Return a proposed namespace name (string) for the `qns` cluster
       under `ctx`. Impls MUST return a non-empty string; callers treat
       nil/blank as an error.")))

;;; ============================================================================
;;; Multimethod Registries
;;; ============================================================================
;;;
;;; One defmulti per protocol. Dispatch is on the :type keyword in the
;;; config map passed by the core composition layer. Concrete impls register
;;; themselves via `(defmethod make-* :algo-name ...)` in sibling namespaces.
;;;
;;; No :default defmethod is registered — callers MUST handle the
;;; IllegalArgumentException ("No method ... for dispatch value") as
;;; :unknown-algorithm explicitly. Silent fallback would mask config typos.

(defmulti make-clusterer
  "Construct an IGraphClusterer instance from a config map.
   Dispatch: `:type` keyword (e.g. :louvain, :label-prop, :connected-components).
   Concrete methods live in sibling namespaces. No :default — an unknown
   :type raises IllegalArgumentException, which callers MUST translate
   to :unknown-algorithm."
  :type)

(defmulti make-scorer
  "Construct an IClusterScorer instance from a config map.
   Dispatch: `:type` keyword (e.g. :classical, :weighted, :conductance-only).
   Concrete methods live in sibling namespaces. No :default — an unknown
   :type raises IllegalArgumentException, which callers MUST translate
   to :unknown-algorithm."
  :type)

(defmulti make-ranker
  "Construct an IClusterRanker instance from a config map.
   Dispatch: `:type` keyword (e.g. :cohesion-first, :pareto, :linear-combo).
   Concrete methods live in sibling namespaces. No :default — an unknown
   :type raises IllegalArgumentException, which callers MUST translate
   to :unknown-algorithm."
  :type)

(defmulti make-namer
  "Construct an INameSuggester instance from a config map.
   Dispatch: `:type` keyword (e.g. :token-freq, :llm, :kg-tag).
   Concrete methods live in sibling namespaces. No :default — an unknown
   :type raises IllegalArgumentException, which callers MUST translate
   to :unknown-algorithm."
  :type)
