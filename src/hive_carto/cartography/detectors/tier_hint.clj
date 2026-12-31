;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.detectors.tier-hint
  "Step 1c — derive a detector's scheduler tier from its declared footprint.

   Why
   ---
   `cache.config :detector :tiers` enumerates every detector by hand, which
   is brittle: a newly registered detector silently falls into the
   conservative `:expensive` bucket and pays full TTL even when it touches
   almost nothing. Detectors already declare a `:footprint` map (see
   `cartography.detectors.core/register!`) — we can derive the tier from
   that and only fall back to `:expensive` when the footprint is silent.

   Heuristic (kept deliberately readable)
   --------------------------------------
   A detector is `:cheap` when its footprint is *narrow*:
     - declares no graph relations OR only the lowest-cost relation
       (`:depends-on`)
     - touches ≤ 3 form-types
     - honours `:ns-pattern` (callers can scope it down)
     - explicit `:tier :cheap` always wins

   It is `:expensive` when the footprint signals a wide sweep:
     - traverses any of #{:implements :refines :supersedes :contradicts}
     - touches ≥ 4 form-types
     - explicit `:tier :expensive`
     - footprint missing or empty (conservative — a detector that didn't
       declare its dependencies must be assumed to touch everything)

   Pure: takes a footprint map (or detector key looked up in the registry)
   and returns `:cheap | :expensive`. No side effects, no transitive ns
   loading, safe to call from the scheduler hot path."
  (:require [hive-carto.cartography.detectors.core :as det]
            [hive-cache.config :as cache-config]))

;; =============================================================================
;; Constants
;; =============================================================================

(def ^:private heavy-relations
  "Relations whose traversal pulls a meaningful slice of the KG. Any of
   these in a detector footprint is treated as the expensive tier."
  #{:implements :refines :supersedes :contradicts})

(def ^:private narrow-form-type-budget
  "Detectors that touch this many form-types or fewer are eligible for
   :cheap. Above this, even a thin relation set forces :expensive because
   the per-form work dominates."
  3)

;; =============================================================================
;; Pure heuristic
;; =============================================================================

(defn classify-footprint
  "Pure heuristic: footprint map → `:cheap | :expensive`.

   Recognized keys (all optional):
     :tier         — explicit override (`:cheap | :expensive`); highest priority
     :form-types   — set/coll of form-types the detector reads
     :relations    — set/coll of KG edge relations the detector traverses

   `nil`, missing, or `{}` footprint → `:expensive` (conservative)."
  [footprint]
  (let [fp (or footprint {})]
    (cond
      ;; Explicit override always wins.
      (= :cheap     (:tier fp))                                   :cheap
      (= :expensive (:tier fp))                                   :expensive

      ;; Empty footprint = unknown blast radius.
      (empty? fp)                                                 :expensive

      ;; Heavy graph traversal pushes to :expensive.
      (some heavy-relations (or (:relations fp) #{}))             :expensive

      ;; Wide form-type sweep pushes to :expensive.
      (> (count (or (:form-types fp) #{})) narrow-form-type-budget) :expensive

      ;; Otherwise the footprint is narrow enough to schedule cheaply.
      :else                                                       :cheap)))

;; =============================================================================
;; Registry lookup
;; =============================================================================

(defn hint-from-registry
  "Look up `detector-key` (keyword or string) in the live detector
   registry and classify by footprint. Returns `:cheap | :expensive`,
   or `nil` when the detector is not registered (caller decides the
   downstream fallback)."
  [detector-key]
  (when-let [fp (det/detector-footprint detector-key)]
    (classify-footprint fp)))

;; Installs this ns's classifier as the one hive-cache.config/detector-tier
;; consults.
(cache-config/register-tier-hint! hint-from-registry)
