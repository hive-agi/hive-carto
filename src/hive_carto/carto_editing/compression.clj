;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.compression
  "Compression modes for enriched carto reads.

   Three modes control how much KG context is included in enriched file
   read responses, balancing token efficiency against completeness:

   - **:auto** (default) — Outline + relation summaries only.
     Most token-efficient. Good for general navigation. Returns form names
     with type/visibility and summary counts like '3 callers, 2 callees'.

   - **:full** — Outline + full form content + all KG context.
     Callers include file:line, all edge details are preserved.
     Use for deep investigation or impact analysis.

   - **:minimal** — Just form boundaries (start-line, end-line) + staleness flag.
     Absolute minimum for lightweight checks like 'is this form stale?'

   The mode is passed via event params (e.g. {:mode :full}) or defaults to :auto.

   All functions are pure — no side effects, no requiring-resolve.")

;; =============================================================================
;; Relation Summaries (for :auto mode)
;; =============================================================================

(defn- summarize-relations
  "Summarize relation edges into a compact string.
   E.g., '3 callers, 1 callee, 0 implements'."
  [form]
  (let [n-callers    (count (:callers form))
        n-callees    (count (:callees form))
        n-implements (count (:implements form))]
    (str n-callers " caller" (when (not= 1 n-callers) "s")
         ", " n-callees " callee" (when (not= 1 n-callees) "s")
         (when (pos? n-implements)
           (str ", " n-implements " implement" (when (not= 1 n-implements) "s"))))))

(defn- staleness-flag
  "Return :fresh or :stale based on staleness score threshold (0.5)."
  [form]
  (let [score (or (:staleness-score form) 0.0)]
    (if (< score 0.5) :fresh :stale)))

;; =============================================================================
;; Mode: :auto — outline + relation summaries
;; =============================================================================

(defn- compress-auto
  "Compress enrichment to outline + relation summaries.
   Returns a vector of concise form maps."
  [enrichment]
  (let [forms (:forms enrichment)]
    (assoc enrichment
           :forms
           (mapv (fn [form]
                   {:qn               (:qn form)
                    :id               (:id form)
                    :staleness        (staleness-flag form)
                    :relation-summary (summarize-relations form)})
                 forms))))

;; =============================================================================
;; Mode: :full — everything, callers with file:line detail
;; =============================================================================

(defn- compress-full
  "Full mode: retain all enrichment data as-is.
   Only adds staleness flag for convenience."
  [enrichment]
  (let [forms (:forms enrichment)]
    (assoc enrichment
           :forms
           (mapv (fn [form]
                   (assoc form :staleness (staleness-flag form)))
                 forms))))

;; =============================================================================
;; Mode: :minimal — just form boundaries + staleness
;; =============================================================================

(defn- compress-minimal
  "Minimal mode: form boundaries and staleness only.
   Strips content, edges, and all KG context."
  [enrichment]
  (let [forms (:forms enrichment)]
    (assoc enrichment
           :forms
           (mapv (fn [form]
                   {:qn        (:qn form)
                    :id        (:id form)
                    :staleness (staleness-flag form)})
                 forms)
           ;; Remove top-level enrichment that is only useful in auto/full
           :mode :minimal)))

;; =============================================================================
;; Public API
;; =============================================================================

(defn compress-enrichment
  "Compress raw enrichment data according to the specified mode.

   Arguments:
   - enrichment: The raw carto enrichment map (from carto-enrich-interceptor),
                 expected keys: :file, :forms, :stale?, :form-count
   - mode:       Compression mode keyword — :auto (default), :full, or :minimal

   Returns the enrichment map with :forms compressed per the mode.
   Unknown modes fall back to :auto.

   Pure function — no side effects."
  [enrichment mode]
  (let [effective-mode (if (#{:auto :full :minimal} mode) mode :auto)]
    (-> (case effective-mode
          :auto    (compress-auto enrichment)
          :full    (compress-full enrichment)
          :minimal (compress-minimal enrichment))
        (assoc :mode effective-mode))))

(defn enrichment-mode
  "Extract the compression mode from event params.
   Looks for :mode key in params, defaults to :auto.

   Pure function."
  [params]
  (let [m (:mode params)]
    (if (#{:auto :full :minimal} m) m :auto)))
