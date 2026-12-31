;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.preview
  "Pluggable preview renderers for write-form dry-run output.

   OCP/DIP: new variants added by extending IPreviewRenderer; handler
   depends on the protocol, not concrete impls. Runtime variant selection
   (config default + per-call override) enables A/B benchmarking of
   preview shapes across drones/LLMs.

   Variants
   --------
   :minimal      — form-scope diff only (DEFAULT). Drops :new-content.
   :verbose      — legacy shape; includes :new-content (whole file).
   :unified-diff — synth @@ header diff string from replaced-lines +
                   form strings. No external diff lib.
   :form-only    — bare :old-form-str + :new-form-str (minimum payload).

   Selection
   ---------
   1. Per-call  — MCP param :preview-variant kw
   2. Config    — HIVE_CARTO_PREVIEW_VARIANT env → config/preview-variant
   3. Fallback  — :minimal

   Benchmark
   ---------
   Every render dispatches :carto/preview-rendered event with
     {:variant kw :bytes int :latency-ms double}
   Hive-tracking captures for A/B corpus comparison."
  (:require [clojure.string :as str]
            [hive-carto.carto-editing.config :as config]
            [hive-dsl.result :refer [rescue]]
            [hive.events :as ev]))

;; =============================================================================
;; Protocol
;; =============================================================================

(defprotocol IPreviewRenderer
  (-render [this splice base]
    "Shape the preview payload.
     splice : {:new-content :old-form-str :new-form-str :replaced-lines}
     base   : {:command :qn :file :mode :ok :preview?}
     → preview map ready to wrap as MCP text-result."))

;; =============================================================================
;; Shared helpers
;; =============================================================================

(defn- common-fields
  "Fields every variant carries — preview?, sig-change, impact placeholders."
  [base]
  (assoc base
         :preview?   true
         :sig-change nil
         :impact     {:caller-count 0 :warnings-queued? false}))

;; =============================================================================
;; Variants
;; =============================================================================

(defrecord MinimalRenderer []
  IPreviewRenderer
  (-render [_ splice base]
    (assoc (common-fields base)
           :replaced-lines (:replaced-lines splice)
           :old-form-str   (:old-form-str splice)
           :new-form-str   (:new-form-str splice))))

(defrecord VerboseRenderer []
  IPreviewRenderer
  (-render [_ splice base]
    (assoc (common-fields base)
           :replaced-lines (:replaced-lines splice)
           :new-content    (:new-content splice)
           :old-form-str   (:old-form-str splice)
           :new-form-str   (:new-form-str splice))))

(defrecord FormOnlyRenderer []
  IPreviewRenderer
  (-render [_ splice base]
    (assoc (common-fields base)
           :old-form-str (:old-form-str splice)
           :new-form-str (:new-form-str splice))))

(defn- prefix-lines
  "Prefix every line of s with p. Empty string → empty output."
  [p s]
  (if (str/blank? s)
    ""
    (->> (str/split-lines s)
         (map #(str p %))
         (str/join "\n"))))

(defn- line-count [s]
  (if (str/blank? s) 0 (count (str/split-lines s))))

(defn unified-diff-str
  "Synthesize minimal unified-diff text from the splice form strings.
   No external diff lib — line counts derived from form strings."
  [{:keys [replaced-lines old-form-str new-form-str]} {:keys [file qn]}]
  (let [[start _end] (or replaced-lines [1 1])
        old-n        (line-count old-form-str)
        new-n        (line-count new-form-str)]
    (str "--- a/" file " (" qn ")\n"
         "+++ b/" file " (" qn ")\n"
         "@@ -" start "," old-n " +" start "," new-n " @@\n"
         (prefix-lines "-" old-form-str)
         (when (seq (or old-form-str "")) "\n")
         (prefix-lines "+" new-form-str)
         (when (seq (or new-form-str "")) "\n"))))

(defrecord UnifiedDiffRenderer []
  IPreviewRenderer
  (-render [_ splice base]
    (assoc (common-fields base)
           :replaced-lines (:replaced-lines splice)
           :diff           (unified-diff-str splice base))))

;; =============================================================================
;; Registry
;; =============================================================================

(def renderers
  {:minimal      (->MinimalRenderer)
   :verbose      (->VerboseRenderer)
   :form-only    (->FormOnlyRenderer)
   :unified-diff (->UnifiedDiffRenderer)})

(defn variants
  "Return the set of registered variant keys."
  []
  (set (keys renderers)))

;; =============================================================================
;; Benchmark event
;; =============================================================================

(defn- emit-bench!
  "Fire-and-forget dispatch of :carto/preview-rendered for A/B corpus.
   Silent on any failure: the benchmark must never break user output.

   Dispatches through hive.events, which owns the registry the host also
   dispatches through. It previously soft-resolved
   the host's events.core dispatch-async, a var that has never existed, so
   `when-let` bound nil and this emitted nothing at all."
  [variant bytes latency-ms]
  (rescue nil
    (ev/dispatch [:carto/preview-rendered
                  {:variant    variant
                   :bytes      bytes
                   :latency-ms latency-ms}])))

;; =============================================================================
;; Public entry
;; =============================================================================

(defn resolve-variant
  "Pick variant kw. Per-call > config > :minimal."
  [variant-param]
  (let [candidate (or variant-param
                      (config/preview-variant)
                      :minimal)]
    (if (contains? renderers candidate)
      candidate
      :minimal)))

(defn render
  "Dispatch preview rendering through configured/requested variant.

   Params
   ------
   splice : map from structural/splice-form-at
   base   : envelope map with :command :qn :file :mode :ok
   opts   : {:variant kw?} — per-call override

   Returns the preview map with :preview-variant field appended for
   downstream correlation."
  ([splice base] (render splice base nil))
  ([splice base {:keys [variant]}]
   (let [v          (resolve-variant variant)
         renderer   (renderers v)
         start-ns   (System/nanoTime)
         result     (-render renderer splice base)
         latency-ms (double (/ (- (System/nanoTime) start-ns) 1e6))
         bytes      (count (pr-str result))]
     (emit-bench! v bytes latency-ms)
     (assoc result :preview-variant v))))
