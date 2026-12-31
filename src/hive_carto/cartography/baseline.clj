;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.baseline
  "Scope baseline classification — pure layer of the auto-sync pipeline.

   CPPB role:
     Collect → `collect-state` (thin wrapper around query/query-stale)
     Promote → `classify` (pure: state-map → strategy descriptor)

   The strategy descriptor drives `handlers.auto/handle-auto`, which dispatches
   to either a full scan (cold scope) or incremental sync (warm scope)."
  (:require [hive-carto.cartography.query :as query]
            [hive-carto.cartography.scan.capability :as capability]
            [hive-dsl.result :as r]))

;; =============================================================================
;; Domain
;; =============================================================================

(def ^:private strategies
  "Closed set of routing decisions. Boundary handler must dispatch on these."
  #{:cold :warm :warm-stale :warm-fresh})

(defn- stored-scan-result
  "The last finalized scan result for `scope`, via the
   `handlers.core/scan-state-snapshot` seam (lazy-resolved to dodge a load
   cycle through handlers.core), or nil when the seam is unavailable / on any
   error. nil is UNKNOWN, never an empty result."
  [scope]
  (r/rescue nil
    (when-let [snap (requiring-resolve
                     'hive-carto.cartography.handlers.core/scan-state-snapshot)]
      (:result (snap scope)))))

;; =============================================================================
;; Collect (effectful leaf — single IO call to query-stale)
;; =============================================================================

(defn collect-state
  "Gather raw baseline state for a scope. Two IO calls, BOTH injectable.

   `result-fn` maps a scope to the last finalized scan result, and defaults to
   the lazy-resolved scan-state seam. It is a parameter rather than a direct
   call so a test can supply the stamp without reaching the shared store — the
   same reason `query-stale` is redefinable at the seam.

   Returns the raw shape from query-stale, plus :scope for downstream
   traceability and :edge-classes — the stamp the last finalized scan left,
   `#{}` when it left none, nil when there is no result to read."
  ([params] (collect-state stored-scan-result params))
  ([result-fn {:keys [scope]}]
   (let [s (query/query-stale {:scope scope})]
     (assoc s
            :scope scope
            :edge-classes (capability/stamp-of (result-fn scope))))))

;; =============================================================================
;; Promote (pure — state → strategy descriptor)
;; =============================================================================

(defn classify
  "Pure classification of scope state into a routing strategy.

   Input shape (from `collect-state`):
     {:total-tracked  N      ; baseline size (derived from :stored-hashes when absent)
      :stored-hashes  {..}   ; optional; only read as the :total-tracked fallback
      :stale-files    [...]  ; stale entries (modified|deleted)
      :changed-count  N      ; derived from :stale-files when absent
      :edge-classes   #{..}  ; the last scan's capability stamp; nil = UNKNOWN
      :scope          str}

   Output:
     {:strategy   :cold | :warm-fresh | :warm-stale
      :baseline   N        ; tracked file count
      :stale      N        ; changed file count
      :deleted    N        ; deleted file count
      :scope      str}
     plus, only when the stamp forced a full scan:
     {:escalated :edge-classes-behind :missing-edge-classes [kw ...]}

   Strategy semantics:
     :cold        baseline empty, OR the stored stamp predates an edge class
                  this scanner mints — a delta sync cannot add a class it has
                  no changed file to hang on, so the whole scope is re-scanned
     :warm-fresh  baseline present, stamp current, no stale files — no-op
     :warm-stale  baseline present, stamp current, >=1 stale file — sync

   A nil stamp is UNKNOWN and never escalates: the expense of a full scan is
   not justified by a probe that could not answer."
  [{:keys [total-tracked stored-hashes stale-files changed-count edge-classes scope]}]
  (let [tracked  (or total-tracked (count stored-hashes))
        stale    (or changed-count (count stale-files))
        deleted  (->> stale-files
                      (filter #(= :deleted (:change %)))
                      count)
        behind?  (and (pos? tracked) (capability/behind? edge-classes))
        strategy (cond
                   (zero? tracked) :cold
                   behind?         :cold
                   (pos? stale)    :warm-stale
                   :else           :warm-fresh)]
    (cond-> {:strategy strategy
             :baseline tracked
             :stale    stale
             :deleted  deleted
             :scope    scope}
      behind? (assoc :escalated :edge-classes-behind
                     :missing-edge-classes
                     (vec (sort (capability/missing edge-classes)))))))

;; =============================================================================
;; Composed (Collect → Promote)
;; =============================================================================

(defn classify-scope
  "Convenience: collect raw state, then classify. Used by `handlers.auto`.

   Use `collect-state` + `classify` separately when the raw state is also
   needed downstream (e.g. to feed force-rescan paths into sync). The 2-arity
   threads an injected scan-result reader through to `collect-state`."
  ([params] (classify-scope stored-scan-result params))
  ([result-fn params]
   (-> (collect-state result-fn params)
       classify)))

;; =============================================================================
;; Strategy Predicates (for boundary dispatch)
;; =============================================================================

(defn cold? [{:keys [strategy]}] (= :cold strategy))
(defn warm-stale? [{:keys [strategy]}] (= :warm-stale strategy))
(defn warm-fresh? [{:keys [strategy]}] (= :warm-fresh strategy))

(defn known-strategy?
  "Guard against unexpected dispatch values — used by handler default-arm."
  [{:keys [strategy]}]
  (contains? strategies strategy))
