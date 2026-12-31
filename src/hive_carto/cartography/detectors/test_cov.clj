;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.detectors.test-cov
  "Test-coverage-by-callers detector — surfaces public defs that are
   called from production code but have ZERO test callers.

   Algorithm
   ---------
   1. Enumerate every PUBLIC def in `:scope` via `cq/carto-search` with
      `:visibility \"public\"`.
   2. For each public def, fetch its incoming call edges via
      `cq/carto-callers`.
   3. Classify each caller as `:test` or `:prod` using two signals:
        - the caller's namespace (qn prefix) ends with `-test`
        - the caller's source file lives under a `/test/` directory
      Either signal is sufficient — both being absent yields `:prod`.
   4. Surface a candidate iff it has ≥1 prod caller AND 0 test callers.
   5. Score confidence by prod-caller volume:
        0.9  — heavily-used (≥5 prod callers): missing tests is high-impact
        0.7  — moderately-used (2-4 prod callers)
        0.5  — single prod caller (still worth covering)

   Output shape (per `core/register!` contract, with two extra keys):
     {:qn :file :line :reason :confidence
      :prod-caller-count :test-caller-count}

   The detector tolerates missing carto-store data: an empty scope or
   an exception during search yields `[]` rather than throwing."
  (:require [clojure.string :as str]
            [hive-carto.carto-editing.queries :as cq]
            [hive-carto.cartography.detectors.core :as core]
            [hive-dsl.result :refer [rescue]]))

;; =============================================================================
;; Helpers — caller classification
;; =============================================================================

(defn- ns-of
  "Return the namespace portion of a qualified name, or nil."
  [qn]
  (when (and qn (string? qn))
    (when-let [i (str/last-index-of qn "/")]
      (subs qn 0 i))))

(defn- test-namespace?
  "True when a caller qn lives in a namespace ending with `-test`.
   Matches the standard clojure.test convention used across the project."
  [caller-qn]
  (let [n (ns-of caller-qn)]
    (boolean
     (and (string? n)
          (str/ends-with? n "-test")))))

(defn- test-file?
  "True when the caller's source path lives under a `/test/` directory.
   Matches both Unix-style absolute paths and project-relative paths."
  [caller-file]
  (boolean
   (and (string? caller-file)
        (or (str/includes? caller-file "/test/")
            (str/starts-with? caller-file "test/")))))

(defn- test-caller?
  "Classify a caller row as a test caller. Either ns-suffix `-test` OR
   file under `/test/` is sufficient — both being absent makes it prod."
  [{:keys [qn file]}]
  (or (test-namespace? qn)
      (test-file? file)))

;; =============================================================================
;; Helpers — counting + scoring
;; =============================================================================

(defn- caller-counts
  "Split caller rows into prod vs test counts. Returns
   `{:prod n :test n}`."
  [caller-rows]
  (reduce (fn [acc row]
            (if (test-caller? row)
              (update acc :test inc)
              (update acc :prod inc)))
          {:prod 0 :test 0}
          caller-rows))

(defn- score-confidence
  "Pick a confidence band based on prod-caller volume. See ns docstring."
  [prod-count]
  (cond
    (>= prod-count 5) 0.9
    (>= prod-count 2) 0.7
    :else             0.5))

(defn- build-reason
  "Human-readable explanation surfaced in the detector row."
  [prod-count]
  (str "public def has " prod-count
       " prod caller" (when (not= 1 prod-count) "s")
       " but zero test callers"))

;; =============================================================================
;; Helpers — carto query wrappers (never propagate errors)
;; =============================================================================

(defn- safe-callers
  "Return caller rows for `qn` in `scope`, or [] on any failure. Test
   coverage detection must not propagate carto errors."
  [qn scope]
  (rescue []
    (vec (cq/carto-callers {:qn qn :scope scope}))))

(defn- safe-public-defs
  "Enumerate every public def in `scope`. Returns [] on failure."
  [scope]
  (rescue []
    (vec (cq/carto-search {:ns-pattern "" :code-only? true
                               :scope      scope
                               :visibility "public"
                               :limit      5000}))))

;; =============================================================================
;; Candidate construction
;; =============================================================================

(defn- ->candidate
  "Project a public-def row + its caller counts into a detector result.
   Returns nil when the row should not be surfaced (has test callers, or
   has no prod callers)."
  [{:keys [qn file line]} {:keys [prod test]}]
  (when (and (pos? prod) (zero? test))
    {:qn                 qn
     :file               file
     :line               line
     :reason             (build-reason prod)
     :confidence         (score-confidence prod)
     :prod-caller-count  prod
     :test-caller-count  test}))

(defn- candidates-of
  "Pure-ish core: given enumerated public-def rows, yield candidates.
   Side-effect surface lives in `safe-callers`."
  [public-rows scope]
  (->> public-rows
       (keep (fn [{:keys [qn] :as row}]
               (when (and (string? qn) (not (str/blank? qn)))
                 (let [callers (safe-callers qn scope)
                       counts  (caller-counts callers)]
                   (->candidate row counts)))))
       vec))

;; =============================================================================
;; run-fn
;; =============================================================================

(defn run-fn
  "Detector entry-point. See ns docstring for algorithm + scoring.

   `params` keys honored: :scope (str, required), :limit, :min-confidence.
   The dispatcher applies :limit / :min-confidence post-hoc, so this
   run-fn only uses :scope to enumerate."
  [{:keys [scope]}]
  (let [scope' (when (string? scope) (not-empty (str/trim scope)))]
    (if-not scope'
      []
      (candidates-of (safe-public-defs scope') scope'))))

;; =============================================================================
;; Registration (top-level side effect, per detector contract)
;; =============================================================================

(core/register!
 :test-cov
 {:name        "test-cov"
  :description (str "Public defs that are called from prod code but have "
                    "zero test callers. Confidence scales with prod-caller "
                    "volume (0.9 ≥5 prod, 0.7 for 2-4, 0.5 for 1).")
  :run-fn      #'run-fn
  :footprint   {:ns-pattern-honored? false
                :form-types          #{"defn" "def"}
                :relations           #{:depends-on}
                :params-keys         #{:scope}}})
