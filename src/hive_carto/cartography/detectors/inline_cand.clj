;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.detectors.inline-cand
  "Inline-candidate detector — surfaces small private defs called by
   exactly one caller, the inverse of `extract-namespace`.

   Algorithm
   ---------
   1. Enumerate every private def in `:scope` via
      `cq/carto-search {:visibility \"private\"}`.
   2. For each candidate qn, fetch incoming callers via `cq/carto-callers`.
      Keep only candidates whose caller-count == 1.
   3. Pull the form body via `cq/carto-definition`. Count `:content`
      lines (LOC). Drop candidates whose LOC > `:max-loc` (default 10).
   4. Score confidence:
        0.9  — LOC ≤ 5         (high-value inline)
        0.7  — LOC 6..10       (plausible inline; review needed)
        skip — LOC > :max-loc  (too large; not a single-call inline)

   Why
   ---
   This is the dual to `extract-namespace`. A private fn used in only one
   place is a candidate to be folded back into its caller — the indirection
   no longer earns its keep. Public defs are excluded: they may have
   external callers the carto store does not see.

   Output (per `core/register!` contract)
   --------------------------------------
   {:qn :file :line :reason :confidence}

   Tolerance
   ---------
   - Empty scope → `[]` rather than throwing.
   - Carto failures (no entry, budget breach) silently skip the candidate;
     the detector must not propagate read-path errors.

   Params honored
   --------------
   :scope          (str)  — required, project-id like \"hive-knowledge\"
   :max-loc        (int)  — body-line cap; default 10
   :limit          (int)  — dispatcher post-hoc; not used here
   :min-confidence (num)  — dispatcher post-hoc; not used here"
  (:require [clojure.string :as str]
            [hive-carto.carto-editing.queries :as cq]
            [hive-carto.cartography.detectors.core :as core]
            [hive-dsl.result :refer [rescue]]))

;; =============================================================================
;; Constants
;; =============================================================================

(def ^:private default-max-loc
  "Default LOC ceiling for an inline candidate. Anything larger is
   probably not worth folding back into a single caller."
  10)

(def ^:private high-conf-loc
  "LOC threshold below which we are confident the def is worth inlining."
  5)

;; =============================================================================
;; Helpers
;; =============================================================================

(defn- coerce-max-loc
  "Resolve :max-loc param: positive integer or fall back to default."
  [v]
  (let [n (cond
            (integer? v)              v
            (and (number? v) (pos? v)) (int v)
            (string? v)               (try (Integer/parseInt v)
                                           (catch NumberFormatException _ nil))
            :else                     nil)]
    (if (and n (pos? n)) n default-max-loc)))

(defn- caller-qns
  "Set of distinct caller qns for `qn` in `scope`. Empty set on any failure —
   the detector must not propagate carto errors."
  [qn scope]
  (rescue #{}
    (into #{} (keep :qn) (cq/carto-callers {:qn qn :scope scope}))))

(defn- definition-row
  "Resolve `qn` to its carto-definition row, or nil on miss/failure."
  [qn scope]
  (rescue nil
    (first (cq/carto-definition {:qn qn :scope scope}))))

(defn- count-loc
  "Count source lines in a definition's :content string. Blank/nil → 0."
  [content]
  (if (and (string? content) (not (str/blank? content)))
    (count (str/split-lines content))
    0))

(defn- score
  "Confidence + reason for an inline candidate of `loc` lines.
   Returns nil when `loc` exceeds `max-loc` (caller drops the row)."
  [loc max-loc]
  (cond
    (zero? loc)         nil
    (> loc max-loc)     nil
    (<= loc high-conf-loc)
    {:confidence 0.9
     :reason     (str "private with single caller, body " loc " line"
                      (when (> loc 1) "s") " (≤" high-conf-loc " LOC)")}
    :else
    {:confidence 0.7
     :reason     (str "private with single caller, body " loc " lines"
                      " (" (inc high-conf-loc) "-" max-loc " LOC)")}))

;; =============================================================================
;; Per-row decision
;; =============================================================================

(defn- candidate-row
  "Promote a private-def search row to an inline-candidate result, or nil
   when the row fails any gate (caller-count != 1, body too large, etc).

   Beyond the canonical five the row carries `:loc`, `:caller-count`,
   `:caller-qn` and `:source` — the sole call site and the body that would
   be folded into it.

   Both the size and the `:source` come from VERBATIM disk text. Sizing an
   index snippet counted the elision marker instead of the body, so a long
   function measured a handful of lines and scored as a high-confidence
   candidate; the same snippet was then handed on as the body to splice into
   the caller."
  [{:keys [qn] :as row} scope max-loc]
  (when (and (string? qn) (not (str/blank? qn)))
    (let [callers (caller-qns qn scope)
          n       (count callers)]
      (when (= 1 n)
        (when-let [defn-row (definition-row qn scope)]
          (let [content (cq/carto-source {:qn qn :scope scope
                                          :file (:file defn-row)})
                loc     (count-loc content)]
            (when-let [{:keys [confidence reason]} (score loc max-loc)]
              (cond-> {:qn           qn
                       :file         (or (:file defn-row) (:file row))
                       :line         (or (:line defn-row) (:line row))
                       :reason       reason
                       :confidence   confidence
                       :loc          loc
                       :caller-count n
                       :caller-qn    (first callers)}
                (not (str/blank? (str content))) (assoc :source content)))))))))

;; =============================================================================
;; run-fn
;; =============================================================================

(defn- private-defs-in-scope
  "Enumerate private defs in `scope`. Returns [] on any failure so that
   the detector degrades gracefully on cold/empty stores."
  [scope]
  (rescue []
    (cq/carto-search {:ns-pattern "" :code-only? true
                          :visibility "private"
                          :scope      scope
                          :limit      5000})))

(defn row->smell
  "Project a detector row to the `:inline-cand` :hive.formula/smell the
   rule-chain consumes. nil when the row names no single caller — an inline
   edits the CALL SITE, so a candidate with no caller qn is not actionable.

   The caller is declared under `:related-qns`: this is the first smell whose
   repair spans two forms, and `formulas.hydrate` fans out over that key to
   fetch the caller's source alongside the callee's."
  [{:keys [qn file line caller-qn caller-count loc source]}]
  (when (and (string? qn) (string? file)
             (string? caller-qn) (not (str/blank? caller-qn))
             (= 1 caller-count))
    (cond-> {:kind         :inline-cand
             :qn           qn
             :file         file
             :caller-qn    caller-qn
             :caller-count caller-count
             :related-qns  [caller-qn]}
      line   (assoc :line line)
      loc    (assoc :loc loc)
      source (assoc :source source))))

(defn run-fn
  "Detector entry-point. See ns docstring for algorithm + scoring."
  [{:keys [scope max-loc]}]
  (let [scope' (when (string? scope) (not-empty (str/trim scope)))]
    (if-not scope'
      []
      (let [cap   (coerce-max-loc max-loc)
            rows  (private-defs-in-scope scope')]
        (->> rows
             (keep #(candidate-row % scope' cap))
             vec)))))

;; =============================================================================
;; Registration (top-level side effect, per detector contract)
;; =============================================================================

(core/register!
 :inline-cand
 {:name        "inline-cand"
  :description (str "Private defs (^:private / defn-) called by exactly "
                    "one caller with body ≤ :max-loc lines (default 10). "
                    "Inverse of extract-namespace — fold the indirection "
                    "back into its sole caller.")
  :run-fn      #'run-fn
  :footprint   {:ns-pattern-honored? false
                :form-types          #{"defn"}
                :relations           #{:depends-on}
                :params-keys         #{:scope :max-loc}}})
