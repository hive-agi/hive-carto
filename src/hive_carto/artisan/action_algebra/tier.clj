;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.tier
  "Code-stratum TIER producer for the action-algebra laws.

   `law.clj` reads `:tier` (key -> int, LOWER = more inner / more stable) to
   arm `effect-flows-inward` (Law 1) and `deps-flow-inward` (Law 2). No real
   source existed: `cartography.detectors.tier-hint` is a FALSE FRIEND — it
   classifies detector SCHEDULER cost (:cheap/:expensive), not a code
   stratum. This ns derives the genuine stratum from the dependency graph.

   Algorithm (lower = inner):
     1. Aggregate def->callee edges into ns-level weighted adjacency
        (reuse `cycle-detect/build-ns-adjacency`).
     2. Condense dependency cycles into a DAG via Tarjan SCC and walk the
        longest path to a sink (`structural.graph/tiers-from-adjacency`) —
        a cycle is ONE stratum, not a paradox.
     3. tier(scc) = longest path from the scc to a SINK along depends-on
        edges. A sink (depends on nothing) is the foundation: tier 0, the
        innermost / most stable layer. A caller is `(inc (max callee-tier))`:
        strictly more outer. So LOWER = more inner, matching law.clj:47-49.

   The PURE core (`tiers-from-adjacency`) is unit-testable with a literal
   graph. The carto-backed `ns-tiers` memoizes per scope — a full-scope SCC
   pass is too costly to recompute on every plan; `invalidate!` busts it."
  (:require [clojure.string :as str]
            [hive-dsl.result :refer [rescue]]
            [hive-carto.carto-editing.queries :as cq]
            [hive-carto.cartography.detectors.cycle-detect :as cyc]
            [hive-carto.structural.graph :as graph]
            [malli.core :as m]))

(defn ns-of
  "Namespace portion of a qn (\"ns/name\" -> \"ns\"); nil when unqualified."
  [qn]
  (when (and qn (string? qn))
    (when-let [i (str/last-index-of qn "/")]
      (subs qn 0 i))))

(m/=> ns-of [:=> [:cat [:maybe :string]] [:maybe :string]])

;; =============================================================================
;; Pure DAG condensation + longest-path tiering (testable with a literal graph)
;; =============================================================================

(defn tiers-from-adjacency
  "PURE: weighted ns-adjacency `{from {to w}}` -> `{ns int}` tier map
   (lower = more inner). An edge `from -> to` means `from` depends on `to`.
   Delegates to `structural.graph/tiers-from-adjacency`."
  [w-adj]
  (graph/tiers-from-adjacency w-adj))

(def TierMap
  "`{ns tier}`: lower = more inner. Every tier is a longest-path length, so >= 0."
  [:map-of [:string {:min 1}] [:int {:min 0}]])

(def WeightedAdjacency
  "`{from {to weight}}`: `from` depends on `to`. Mirrors the input contract of
   `structural.graph/tiers-from-adjacency`, the fn this one delegates to."
  [:map-of {:gen/max 3} [:string {:min 1}] [:map-of {:gen/max 3} [:string {:min 1}] :int]])

(m/=> tiers-from-adjacency [:=> [:cat WeightedAdjacency] TierMap])

;; =============================================================================
;; Carto-backed, memoized per scope
;; =============================================================================

(defonce ^:private cache (atom {}))

(defn- enumerate-rows [scope]
  (rescue [] (cq/carto-search {:ns-pattern "" :scope scope :limit 5000})))

(defn ns-tiers
  "`ns-string -> int` tier map for `scope` (lower = inner). Memoized per
   scope; `invalidate!` busts. Empty map on any carto failure (the laws then
   abstain loudly rather than fabricate a tier — no false positives)."
  [scope]
  (rescue {}
    (or (get @cache scope)
        (let [rows  (enumerate-rows scope)
              w-adj (cyc/build-ns-adjacency rows scope)
              tiers (tiers-from-adjacency w-adj)]
          (swap! cache assoc scope tiers)
          tiers))))

(m/=> ns-tiers [:=> [:cat [:maybe :string]] TierMap])

(defn invalidate!
  "Drop the memoized tier map for `scope` (or all scopes). Call after a scan
   that changed the dependency graph."
  ([] (reset! cache {}))
  ([scope] (swap! cache dissoc scope)))

(m/=> invalidate!
  [:function
   [:=> [:cat] [:map-of [:maybe :string] TierMap]]
   [:=> [:cat [:maybe :string]] [:map-of [:maybe :string] TierMap]]])
