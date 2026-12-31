;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.detectors.cache
  "L3 — CPPB-stratified facade in front of `detectors.core/run-detector`.

   Stratified placement (per CPPB axiom):
     C — Collect : pure key construction (digest of normalized params)
     P — Promote : pure lookup against IHiveCache → CacheLookup ADT
     P — Pipeline: variant dispatch on CacheLookup
                    :hit   → return cached results
                    :stale → return stale + schedule refresh (background)
                    :miss  → with-single-flight + run-detector + store
                    :error → bypass cache, run uncached
     B — Boundary: emit metric events; return enriched envelope

   The MCP handler in `cartography.handlers.detectors` forwards to
   `run-detector-cached` when the cache is enabled in resolved config;
   on disabled, it falls through to `detectors.core/run-detector` directly.

   Side-effect-free in C+P; effects (cache mutations, single-flight
   registry, event dispatch) live exclusively in the inner compute path."
  (:require [hive-dsl.adt                          :as adt]
            [hive-dsl.result :as r :refer [rescue try-effect]]
            [hive-cache.atom-impl        :as ai]
            [hive-cache.config           :as cfg]
            [hive-cache.core             :as cache-core]
            [hive-cache.digest           :as dg]
            [hive-cache.events           :as cev]
            [hive-cache.protocol         :as p]
            [hive-carto.carto-editing.errors   :as cerr]
            [hive-carto.cartography.detectors.core :as detectors]
            [hive-spi.log.ports :as log]
            [hive-carto.cartography.path-anchor :as anchor]))

;; =============================================================================
;; Partial-result detection — guard against caching budget-truncated emptiness
;; =============================================================================

(def ^:private incomplete-tags
  "Carto error tags that mean a query was SILENTLY TRUNCATED — its results
   are partial, not an authoritative empty. Distinct from :carto/no-carto
   (genuine information: file has no indexed snippets)."
  #{:carto/budget-exhausted :carto/query-failed :carto/enrich-truncated})

(defn snapshot-incomplete?
  "Pure predicate: true if `snapshot` (an errors/last-results map of
   {stage {:result <Result> :at <ms>}}, or any seq of [stage entry] pairs such
   as a per-run log) contains an incomplete-result error (`incomplete-tags`)
   recorded at-or-after `start-ms`.

   Informational tags (e.g. :carto/no-carto) and entries timestamped
   before `start-ms` never qualify — a `[]` detector result is only
   PARTIAL when a real truncation happened inside this run's window."
  [snapshot start-ms]
  (boolean
   (some (fn [[_stage {:keys [result at]}]]
           (and (number? at) (>= at start-ms)
                (map? result)
                (contains? incomplete-tags (:error result))))
         snapshot)))

(defn- run-capturing
  "Run detector `detector-kw` with a per-run Result log. Returns
   [rows partial?] where partial? is true only when THIS run recorded an
   incomplete-result error (`snapshot-incomplete?` over its own log), never
   when a concurrent run did."
  [detector-kw params]
  (let [start-ms (System/currentTimeMillis)
        {:keys [value results]} (cerr/capture-run-results
                                 #(detectors/run-detector detector-kw params))]
    [value (snapshot-incomplete? results start-ms)]))

;; =============================================================================
;; C — Collect : pure key construction
;; =============================================================================

(def ^:private post-run-keys
  "Params the MCP handler applies AFTER the run (filter + cap), so they never
   change what a detector computes and never belong in its cache key."
  #{:limit :min-confidence})

(defn- identity-params
  "The params that decide a detector's result. A detector that declares
   :params-keys in its footprint is keyed by `detectors/cache-key`'s projection;
   one that declares none keeps every param except `post-run-keys`, so an
   undeclared detector-specific param still separates entries."
  [detector-kw params]
  (if (contains? (detectors/detector-footprint detector-kw) :params-keys)
    (second (detectors/cache-key detector-kw params))
    (apply dissoc params post-run-keys)))

(defn- normalize-params
  "Strip volatile keys (clock, callback fns) and project to a stable shape.

   Order-stable digest is achieved by `digest/canonical-str` — caller
   only needs to stop volatile values from polluting the hash."
  [params]
  (-> params
      (dissoc :clock-fn :on-progress)
      (->> (into (sorted-map)))))

(defn build-cache-key
  "Detector keyword + scope + params → CacheKey ADT (variant :detector).

   The :args-digest covers `identity-params`, the detector's declared
   footprint projection, so calls differing in :limit / :min-confidence (or
   in keys the footprint does not name) share one entry, and a scheduler
   pre-warm with {:scope s} serves an MCP call for s. Reads the detector
   registry for the footprint.

   The digest also covers the directory `scope` resolves to on this host
   (`root-of`: scope -> dir or nil, default the path anchor's root). Rows
   carry absolute files under that directory, so rows computed while a scope
   resolved to one checkout are never served after it resolves to another,
   as it does when a land or a worktree removal moves it.

   The :corpus-version field encodes both the global `:detector` domain
   counter AND the per-scope detector counter as `\"global/scope\"`.
   Either bump invalidates: a global mass-evict (e.g. config reload)
   bumps the global half; a `:carto/scan-finished` for project-id P
   bumps only the scope half (Step 1b — footprint-aware invalidation).

   Concretely: detectors keyed for scope X survive a scan-finished for
   scope Y, because Y's bump leaves X's scope-half unchanged.

   A third segment, `\"global/scope/code\"`, is the detector's own code
   version (`detectors/detector-code-version`): re-registering the
   detector, which a reload of its namespace does, changes it, so an answer
   computed by the old code is never served as a hit for the new code."
  ([detector-kw scope params]
   (build-cache-key detector-kw scope params #(anchor/-root anchor/*anchor* %)))
  ([detector-kw scope params root-of]
   (let [scope-str (str scope)
         root      (rescue nil (root-of scope-str))]
     (p/cache-key
      :cache-key/detector
      {:detector-name  (name detector-kw)
       :args-digest    (dg/args->digest
                        (normalize-params
                         (assoc (identity-params detector-kw params) ::scope-root root)))
       :scope          scope-str
       :corpus-version (str (cev/current-corpus-version :detector)
                            "/"
                            (cev/current-detector-version scope-str)
                            "/"
                            (detectors/detector-code-version detector-kw))}))))

;; =============================================================================
;; P — Promote / Pipeline : variant dispatch on CacheLookup
;; =============================================================================

(defn- emit!
  "Best-effort metric event emit. Resolves hive.events lazily so this ns
   stays loadable in environments where the bus isn't wired."
  [event-kw payload]
  (rescue nil
    ((requiring-resolve 'hive.events/dispatch) [event-kw payload])))

(defn- compute-and-store!
  "Run the detector, store the result, return the canonical results vec.

   Wrapped in `with-single-flight` so concurrent identical computes
   collapse to one. Cache miss for an :error from the underlying impl
   propagates as an empty vector with logging — the boundary returns it
   tagged with :source :error."
  [cache cache-key detector-kw params ttl-ms]
  (cache-core/with-single-flight
    cache-key
    (fn []
      (let [t0                (System/nanoTime)
            [results partial?] (run-capturing detector-kw params)
            elapsed-ms        (long (/ (- (System/nanoTime) t0) 1e6))]
        ;; NEVER cache a budget-truncated result: a partial `[]` cached for the
        ;; detector TTL (default 600s) would persist a false 'no findings'.
        (if partial?
          (log/debug "skipping cache store — partial result for" detector-kw)
          (try
            (p/store cache cache-key results ttl-ms)
            (catch Throwable t
              (log/debug t "cache store failed for" detector-kw))))
        (emit! :cache/detector-computed
               {:detector detector-kw
                :scope (:scope params)
                :elapsed-ms elapsed-ms
                :result-count (count results)
                :partial partial?})
        (with-meta results {::partial partial?})))))

;; =============================================================================
;; B — Boundary : public API
;; =============================================================================

(defn run-detector-cached
  "Cached run-detector facade. Returns a Result-shaped envelope:

   {:ok      [...detector rows...]  ;; normalized result vector (raw shape)
    :source  :hit | :stale | :miss | :error | :disabled | :checkout
    :elapsed nat-int                  ;; ms when :miss; 0 when :hit
    :ttl-ms  pos-int                  ;; configured TTL for the entry}

   Honours config: when (cache-enabled? :detector) is false, returns
   :disabled and runs the detector directly without touching the cache.
   A detector with :input-source :checkout always runs on current source bytes.

   Detector :run-fn exceptions ALWAYS propagate (every source branch) —
   the MCP handler maps ::detectors/run-fn-failed to error-result. A
   cache-layer failure only downgrades :source to :error; it never
   converts a detector throw into an empty result set.

   :partial reflects only errors recorded by this call's own run.

   `detector-kw`  registry key (keyword preferred; string accepted)
   `params`       same map handed to `detectors/run-detector` — must
                  contain :scope; :limit / :min-confidence are normalized
                  by the upstream handler and are not part of the cache key."
  [detector-kw params]
  (let [det-kw (if (keyword? detector-kw)
                 detector-kw
                 (keyword (str detector-kw)))
        uncached-source (cond
                          (= :checkout (:input-source (detectors/get-detector det-kw))) :checkout
                          (not (cfg/cache-enabled? :detector)) :disabled)]
    (if uncached-source
      (let [t0              (System/nanoTime)
            [rows partial?] (run-capturing det-kw params)]
        {:ok      rows
         :source  uncached-source
         :partial partial?
         :elapsed (long (/ (- (System/nanoTime) t0) 1e6))
         :ttl-ms  0})
      ;; ── Enabled : CPPB pipeline ─────────────────────────────────────────────
      (let [cache    (ai/default-impl)
            scope    (or (:scope params) "")
            cache-k  (build-cache-key det-kw scope params)
            ttl-ms   (cfg/detector-ttl-ms det-kw)
            lookup   (p/lookup cache cache-k)
            variant  (adt/adt-variant lookup)]
        (case variant
          ;; :hit / :stale serve cached values, which are COMPLETE by
          ;; construction (compute-and-store! refuses to cache partials).
          :cache-lookup/hit
          (do (emit! :cache/hit {:detector det-kw :scope scope})
              {:ok      (-> lookup :entry :value)
               :source  :hit
               :partial false
               :elapsed 0
               :ttl-ms  ttl-ms})

          :cache-lookup/stale
          (do (emit! :cache/stale-serve {:detector det-kw :scope scope})
              ;; Stale-while-revalidate: serve old, schedule refresh in bg.
              (future
                (try (compute-and-store! cache cache-k det-kw params ttl-ms)
                     (catch Throwable t
                       (log/debug t "stale-refresh failed" det-kw))))
              {:ok      (-> lookup :entry :value)
               :source  :stale
               :partial false
               :elapsed 0
               :ttl-ms  ttl-ms})

          :cache-lookup/miss
          (let [t0   (System/nanoTime)
                rows (compute-and-store! cache cache-k det-kw params ttl-ms)]
            (emit! :cache/miss {:detector det-kw :scope scope})
            {:ok      rows
             :source  :miss
             :partial (boolean (::partial (meta rows)))
             :elapsed (long (/ (- (System/nanoTime) t0) 1e6))
             :ttl-ms  ttl-ms})

          ;; :cache-lookup/error or unknown — bypass cache, but let the
          ;; detector's own throw propagate: only the LOOKUP failed here.
          (let [t0              (System/nanoTime)
                [rows partial?] (run-capturing det-kw params)]
            (emit! :cache/error {:detector det-kw :scope scope})
            {:ok      rows
             :source  :error
             :partial partial?
             :elapsed (long (/ (- (System/nanoTime) t0) 1e6))
             :ttl-ms  ttl-ms}))))))

(defn run-result
  "Result-monad-friendly variant of `run-detector-cached`. Returns
   (r/ok envelope) on success, (r/err :cache/lookup-error msg) on hard
   failure. Useful when composing into hive-dsl pipelines."
  [detector-kw params]
  (try-effect
    (r/ok (run-detector-cached detector-kw params))))

(defn cache-stats
  "Snapshot per-domain cache stats. Convenience wrapper over the L2 stats."
  []
  (p/stats (ai/default-impl)))