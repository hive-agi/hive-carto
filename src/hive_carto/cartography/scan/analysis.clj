;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.analysis
  "LSP / classpath analysis resolution for the scan pipeline: the time-boxed
   resolve call and the pure projections of its outcome (failure diagnostic,
   empty-analysis guard, classpath-degradation provenance).

   Extracted from `hive-carto.cartography.scan` (an earlier bug report,
   first slice). The facade keeps delegating aliases at the original FQNs, so
   callers and `with-redefs` seams that name `scan/<fn>` are unchanged."
  (:require [hive-contracts.registry :as contracts]
            [hive-dsl.result :as r]
            [clojure.string :as str]))

(def ^:private lsp-resolve-timeout-ms
  "Time-box for classpath/LSP analysis resolution during a full scan. On an
   external clone full of unresolved git deps `clojure -Spath` can wedge for
   minutes — past this budget the scan DEGRADES to source-only indexing
   instead of hanging in :queued (kanban 20260709232939). Env override:
   CARTO_LSP_RESOLVE_TIMEOUT_MS."
  (or (when-let [s (System/getenv "CARTO_LSP_RESOLVE_TIMEOUT_MS")]
        (r/rescue nil (Long/parseLong s)))
      180000))

(defn analysis-failure-diagnostic
  "Project an LSP failure into a bounded, status-safe diagnostic and a readable
   warning. Keep the sidecar's exit code and log location alongside its reason
   so a source-only index cannot be mistaken for a successful full analysis."
  [project-id lsp-result]
  (let [failure (select-keys lsp-result [:error :message :exit-code :log-path :hint])
        reason  (or (:message failure) (some-> (:error failure) name) "unknown failure")]
    {:analysis-failure failure
     :warning (str "Analysis failed for " project-id ": " reason
                   (when (some? (:exit-code failure))
                     (str " (exit code " (:exit-code failure) ")"))
                   (when (:log-path failure)
                     (str "; log: " (:log-path failure)))
                   " — indexed source-only: LSP call graph unavailable; kondo call edges may still be indexed")}))

(defn analysis-result-or-failure
  "Do not treat an empty analysis of a project with Clojure sources as a
   successful LSP scan. Preserve explicit sidecar failures (including exit
   codes); an empty response has no known exit code to report. A successful
   classpath-degraded response still contains project definitions and must
   keep its :degraded/:warning provenance rather than become source-only."
  [result has-clj-sources?]
  (if (and (not (:error result))
           (empty? (:var-defs result))
           has-clj-sources?)
    {:error :analysis/empty-var-defs
     :message "LSP analysis returned no var definitions for a project with Clojure sources"
     :hint "Inspect the sidecar dump log and project classpath resolution"}
    result))

(defn classpath-degradation
  "Project sidecar classpath provenance into the persisted scan report.
   A success is incomplete only when its own result says so, or when the
   injected metadata adapter confirms the same analysis generation is fresh.
   Source-only failures are handled separately by analysis-failure-diagnostic."
  [lsp-result metadata]
  (when-not (:error lsp-result)
    (when-let [reason (or (:degraded lsp-result) (:degraded metadata))]
      {:degraded reason
       :log-path (or (:log-path lsp-result) (:log-path metadata))
       :warnings (vec (distinct (remove nil?
                                       [(:warning lsp-result) (:warning metadata)])))})))

(defn resolve-lsp-data-timeboxed
  "resolve-lsp-data bounded by `lsp-resolve-timeout-ms`. On timeout returns a
   structured {:error :analysis/resolve-timeout ...}; the abandoned future is
   left to finish in the background (JVM cannot safely kill it) — its result
   lands in the sidecar cache for the NEXT scan."
  [params]
  (let [fut (future (contracts/resolve-lsp-data params))
        res (deref fut lsp-resolve-timeout-ms ::timeout)]
    (if (= ::timeout res)
      {:error   :analysis/resolve-timeout
       :fix     :degrade-source-only
       :hint    (str "classpath/LSP resolution exceeded " lsp-resolve-timeout-ms
                     "ms — likely unresolvable git/maven deps in an external clone")
       :message "LSP analysis resolution timed out"}
      res)))

(def ^:private kondo-primary-timeout-ms
  "How long a full scan waits on its kondo prefetch when that prefetch is the
   PRIMARY analysis source (CARTO-SCAN-PERF). Env override:
   CARTO_KONDO_PRIMARY_TIMEOUT_MS."
  (or (when-let [s (System/getenv "CARTO_KONDO_PRIMARY_TIMEOUT_MS")]
        (r/rescue nil (Long/parseLong s)))
      120000))

(defn kondo-primary-enabled?
  "False only when CARTO_KONDO_PRIMARY is \"off\"/\"false\"/\"0\": the A/B
   switch back to always waiting on the LSP sidecar. `env` is the value
   (nil when unset)."
  [env]
  (not (contains? #{"off" "false" "0"} (some-> env str str/trim str/lower-case))))

(defn analysis-source
  "Pure. Which producer answers a full scan's {:var-defs :call-graph}.
   :lsp when the sidecar holds a fresh generation for the project (a cache
   hit, cheap), when no kondo prefetch is running, or when the switch is off.
   :kondo-primary otherwise: a stale or missing dump means a sidecar job the
   scan would wait out (up to the 180 s timebox) before degrading."
  [{:keys [lsp-fresh? prefetch? enabled?]}]
  (if (and enabled? prefetch? (not lsp-fresh?)) :kondo-primary :lsp))

(defn- usable-kondo?
  "A kondo answer that can stand in for the LSP dump: no error and at least
   one var definition (an empty answer must not become a confident zero)."
  [res]
  (boolean (and (map? res) (not (:error res)) (seq (:var-defs res)))))

(defn resolve-analysis
  "Full-scan analysis behind the sidecar freshness gate.

   deps:   {:fresh-fn (project-root -> bool), :lsp-fn (params -> analysis),
            :warm-fn (project-root -> any)?, :timeout-ms long?,
            :enabled? bool? (default true)}
   params: {:project-root str, :kondo-prefetch {:result future}?}

   A fresh sidecar generation answers through `lsp-fn`, as before. Without
   one the kondo prefetch the scan already started answers, projected to the
   resolve-lsp-data contract and tagged :analysis-source :kondo-primary. A
   kondo error, timeout or empty answer falls back to `lsp-fn`, tagged
   :analysis-source :lsp-fallback with :kondo-failure. `fresh-fn` throwing
   reads as not fresh. On the kondo path `warm-fn` (when given) is called
   once, best-effort, so the sidecar still builds a generation for the next
   scan, as the abandoned timebox future used to. Every answer carries :analysis-source and
   :analysis-ms."
  [{:keys [fresh-fn lsp-fn warm-fn timeout-ms enabled?]} {:keys [project-root kondo-prefetch]}]
  (let [t0     (System/nanoTime)
        ms     #(quot (- (System/nanoTime) t0) 1000000)
        fresh? (boolean (r/rescue false (fresh-fn project-root)))
        source (analysis-source {:lsp-fresh? fresh?
                                 :prefetch?  (some? (:result kondo-prefetch))
                                 :enabled?   (if (some? enabled?) enabled? true)})
        lsp!   (fn [tag extra]
                 (merge (lsp-fn {:project-root project-root})
                        {:analysis-source tag :analysis-ms (ms)}
                        extra))]
    (if (= :lsp source)
      (lsp! :lsp nil)
      (let [_   (when warm-fn (r/rescue nil (warm-fn project-root)))
            res (deref (:result kondo-prefetch)
                       (long (or timeout-ms kondo-primary-timeout-ms)) ::timeout)]
        (if (usable-kondo? res)
          (assoc (select-keys res [:var-defs :call-graph])
                 :ns-graph [] :analysis-source :kondo-primary :analysis-ms (ms))
          (lsp! :lsp-fallback
                {:kondo-failure (cond (= ::timeout res) :timeout
                                      (:error res)      (:error res)
                                      :else             :empty-var-defs)}))))))
