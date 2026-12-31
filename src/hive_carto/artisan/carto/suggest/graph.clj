;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.suggest.graph
  "Intra-namespace dependency graph builder for suggest-extraction.

   Reads the carto Knowledge Graph via existing query helpers
   (`carto-editing.queries/carto-search` for node enumeration,
   `carto-editing.queries/carto-callees` for edge fetching) and emits a
   plain `{:nodes :edges}` value suitable for `IGraphClusterer/cluster`.

   Contract
   --------
   - Nodes: every qn whose namespace segment is `ns` (exact match on the
     `ns:` KG tag — strict-ancestor namespaces are excluded).
   - Edges: the subset of KG `:depends-on` edges where BOTH endpoints are
     in `:nodes`. Outbound (in-set -> outside) and inbound (outside ->
     in-set) edges are filtered out — this is the conformal-mapping
     'internal' cut, without the cross-boundary accounting produced by
     `compute-cut-edges` (suggest-extraction does not need the bookkeeping
     until a cluster is finalized).

   Purity
   ------
   Read-only with respect to the KG; no disk writes, no mutable
   interceptor state touched. Runs inside the caller's thread — each
   underlying `carto-*` helper is individually budgeted via
   `run-budgeted`, so we do not introduce a second budget here.

   Unknown-ns handling: returns `{:nodes #{} :edges #{}}` silently. A
   missing namespace is a valid suggest-extraction input (nothing to
   cluster), not an error — see INameSuggester + IGraphClusterer
   contracts which both tolerate empty inputs."
  (:require [hive-carto.artisan.carto.read :as q]))

;;; ============================================================================
;;; qn helpers
;;; ============================================================================

(defn- qn-in-ns?
  "True when `qn` (a string of the form `\"full.namespace/fn-name\"`) belongs
   to `ns` under strict equality on the namespace segment.

   Strict equality — NOT prefix matching. `foo.bar/x` is NOT in `foo`. This
   mirrors the `ns:` KG tag semantics (one tag per qn, exact value)."
  [qn ns]
  (when (and (string? qn) (string? ns))
    (let [slash (.indexOf ^String qn (int \/))]
      (and (pos? slash)
           (= ns (subs qn 0 slash))))))

;;; ============================================================================
;;; Node enumeration
;;; ============================================================================

(defn- fetch-ns-qns
  "Return {:qns #{qn-string} :lines {qn-string int}} for forms whose
   ns-segment equals `ns`.

   Uses `carto-search` with `:ns-pattern ns` (bare pattern = prefix match
   in carto-search semantics, so we post-filter through `qn-in-ns?` to
   enforce strict equality and drop descendant-ns hits). A high `:limit`
   is passed because a single namespace can have hundreds of forms and
   carto-search truncates silently — 10000 is the same ceiling
   `carto-search` uses internally when a name/ns filter is active.
   `:lines` records each form's start line when the search row carries
   one (rows without :line are still nodes, just absent from :lines)."
  [ns scope]
  (let [rows (q/carto-search {:ns-pattern ns
                              :scope      scope
                              :limit      10000})
        hits (into []
                   (filter #(qn-in-ns? (:qn %) ns))
                   rows)]
    {:qns   (into #{} (keep :qn) hits)
     :lines (into {}
                  (keep (fn [{:keys [qn line]}]
                          (when (int? line) [qn line])))
                  hits)}))

;;; ============================================================================
;;; Edge enumeration
;;; ============================================================================

(defn- callee-qns
  "Return a seq of target-qn strings for outgoing :depends-on edges from `qn`.

   `carto-callees` returns rows `[{:qn :file :line :confidence} ...]` where
   `:qn` is the callee (edge target). We extract only the qn — line/file
   are useful for UI affordances but irrelevant to graph topology."
  [qn scope]
  (->> (q/carto-callees {:qn qn :scope scope})
       (keep :qn)))

(defn- intra-ns-edges
  "Build the edge set `#{[from to]}` where both endpoints ∈ `nodes`.

   For each source `from` in `nodes`, pull its callees and retain only
   those whose target is also in `nodes`. Self-edges (recursive defns)
   are preserved — they contribute to intra-cluster cohesion and the
   connected-components clusterer treats them as no-ops on adjacency."
  [nodes scope]
  (reduce
   (fn [acc from]
     (reduce (fn [a to]
               (if (contains? nodes to)
                 (conj a [from to])
                 a))
             acc
             (callee-qns from scope)))
   #{}
   nodes))

;;; ============================================================================
;;; Public API
;;; ============================================================================

(defn build-intra-ns-graph
  "Build intra-namespace dependency graph for suggest-extraction.

   Params: ns (string), scope (project-id string)
   Returns: {:nodes #{qn-string}, :edges #{[from-qn to-qn]},
             :lines {qn-string int}}

   Nodes: every qn whose namespace is `ns`.
   Edges: :depends-on edges where BOTH endpoints are in :nodes
          (intra-ns only; outbound/inbound filtered).
   Lines: form start line per qn when known — additive key; consumers of
          the bare {:nodes :edges} shape are unaffected."
  [ns scope]
  (let [{:keys [qns lines]} (fetch-ns-qns ns scope)]
    (if (empty? qns)
      {:nodes #{} :edges #{} :lines {}}
      {:nodes qns
       :edges (intra-ns-edges qns scope)
       :lines lines})))
