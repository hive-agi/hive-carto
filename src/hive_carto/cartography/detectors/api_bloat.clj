;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.detectors.api-bloat
  "API-bloat detector — public defs whose every caller lives in the same ns.

   Rationale
   ---------
   A `defn` (or `def`) without `^:private`/`defn-` advertises an external
   API contract. When every observed caller turns out to live in the
   declaring namespace itself, the public visibility is overstated:
   nothing outside the ns actually consumes the var, so the surface
   area is bloat and the def is a candidate for `defn-`/`^:private`.

   Distinct from `:dead-code`
   --------------------------
   :dead-code flags vars with **zero callers** that are unreachable
   from any entry-point. :api-bloat flags vars that ARE used internally
   (≥1 caller) but never crossed the namespace boundary.

   Algorithm
   ---------
   1. Enumerate every `visibility:public` def in `:scope` via
      `cq/carto-search` (form-types `defn` and `def`), MINUS test code
      (`*-test` namespaces and anything under a `test/` root) — a public
      test helper is read by clojure.test and its siblings, not promised
      to a consumer, so it is never API bloat.
   2. Fetch every candidate's incoming callers in one
      `cq/batch-call-edges-by-qn` query.
   3. Keep the candidate iff:
        - caller-count ≥ 1, AND
        - every caller's ns equals the candidate's own ns.
   4. Score confidence:
        0.9 — no docstring; the def doesn't even pretend to be API.
        0.6 — docstring present; could be intentional public API
              that downstream simply hasn't picked up yet.

   Output shape (per `core/register!` contract)
     {:qn :file :line :reason :confidence}

   Tolerates missing carto-store data: empty/blank scope yields []
   rather than throwing. One cancellable wall-clock budget bounds the whole
   detector; a timeout returns accumulated rows and records a partial result."
  (:require [clojure.string :as str]
            [hive-carto.carto-editing.queries :as cq]
            [hive-carto.carto-editing.errors :as cerr]
            [hive-carto.carto-editing.read-file :as read-file]
            [hive-carto.cartography.detectors.core :as core]
            [hive-dsl.result :refer [rescue]]
            [hive-carto.cartography.detectors.scope-defs :as scope-defs]))

;; =============================================================================
;; Constants
;; =============================================================================

(def ^:private candidate-form-types
  "Form types that can sport a public ns surface. defmulti/defprotocol/defrecord
   are excluded — they have legitimate dispatch reasons to stay public even
   when only the host ns calls them directly."
  #{"defn" "def"})

(def ^:private enumerate-limit
  "Hard cap on the number of public defs scanned per run. Keeps a single
   detector pass bounded even on very large scopes."
  5000)

(def ^:private detector-budget-ms
  "Hard wall-clock ceiling for one api-bloat pass. Kept below the interactive
   Carto tool budget so this detector returns control before its caller times
   out. Tests may request a smaller `:timeout-ms`; callers cannot raise it."
  55000)

;; =============================================================================
;; Helpers
;; =============================================================================

(defn- ns-of
  "Return the namespace portion of a qualified name `ns/name`, or nil
   when `qn` is unqualified or non-string."
  [qn]
  (when (and qn (string? qn))
    (when-let [i (str/last-index-of qn "/")]
      (subs qn 0 i))))

(defn- short-name
  "Name portion of a qualified name, or nil for malformed input."
  [qn]
  (when-let [ns-name (ns-of qn)]
    (subs qn (inc (count ns-name)))))

(defn- docstring?
  "Does `file-docstrings` contain a non-blank docstring for `qn`?"
  [file-docstrings qn]
  (let [ds (get file-docstrings (short-name qn))]
    (boolean (and (string? ds) (not (str/blank? ds))))))

(defn- effective-budget-ms
  "Clamp an optional positive test/caller budget to detector-budget-ms."
  [timeout-ms]
  (let [requested (cond
                    (number? timeout-ms) (long timeout-ms)
                    (string? timeout-ms) (parse-long timeout-ms)
                    :else nil)]
    (if (and requested (pos? requested))
      (min requested detector-budget-ms)
      detector-budget-ms)))

(defn- expired?
  [deadline-ns cancelled?]
  (or @cancelled?
      (Thread/interrupted)
      (not (neg? (- (System/nanoTime) deadline-ns)))))

(defn- record-partial!
  [budget-ms completed phase]
  (cerr/record-result!
   :api-bloat
   (cerr/carto-err :carto/budget-exhausted
                   {:stage :api-bloat
                    :phase phase
                    :budget-ms budget-ms
                    :completed completed})))

(defn- candidate-form-type?
  "True when `row` is a public form-type we want to flag."
  [row]
  (and (= "public" (some-> (:visibility row) str))
       (contains? candidate-form-types
                  (some-> (:type row) str))))

(defn- test-ns?
  "True when `ns-str` names a test namespace."
  [ns-str]
  (boolean (and (string? ns-str) (str/ends-with? ns-str "-test"))))

(defn- test-file?
  "True when `file` is a test source file (under any `/test/` directory or
   anchored at `test/`). Catches the fixture / test-support namespaces that
   carry no `-test` suffix."
  [file]
  (boolean
   (and (string? file)
        (or (str/includes? file "/test/")
            (str/starts-with? file "test/")))))

(defn- test-code?
  "True when `row` is itself test code, whose public surface is not an API
   claim: a test helper is public because `clojure.test` and its sibling
   namespaces read it, never because a consumer was promised it. Flagging
   them buried the real findings — 251 in hive-agent, mostly this."
  [row]
  (or (test-ns? (ns-of (:qn row)))
      (test-file? (:file row))))

;; =============================================================================
;; Bloat classification
;; =============================================================================

(defn- internal-only?
  "True when `callers` is non-empty and every caller's ns equals
   `def-ns`. Accepts batched caller qn strings and legacy carto-callers rows.
   Callers whose ns cannot be parsed are treated as foreign (conservative:
   prevents false positives)."
  [def-ns callers]
  (and (seq callers)
       (every? (fn [c]
                 (let [caller-qn (if (string? c) c (:qn c))
                       c-ns     (ns-of caller-qn)]
                   (and c-ns (= c-ns def-ns))))
               callers)))

(defn- score-row
  "Pick a confidence + reason for an api-bloat candidate.

   `caller-count` is the number of incoming same-ns callers."
  [caller-count docstring?]
  (let [conf   (if docstring? 0.6 0.9)
        reason (if docstring?
                 (str "public surface used only inside its own ns "
                      "(" caller-count " same-ns caller"
                      (when (not= 1 caller-count) "s")
                      "); has docstring — possible intentional API")
                 (str "public surface used only inside its own ns "
                      "(" caller-count " same-ns caller"
                      (when (not= 1 caller-count) "s")
                      "); no docstring — likely should be private"))]
    {:confidence conf :reason reason}))

;; =============================================================================
;; run-fn
;; =============================================================================

(defn- candidate->result
  "Resolve a single carto-search row into either nil (not bloat) or a
   canonical detector result map."
  [row callers file-docstrings]
  (let [qn      (:qn row)
        def-ns  (ns-of qn)]
    (when (and def-ns (internal-only? def-ns callers))
      (let [n-callers (count callers)
            ds?       (docstring? file-docstrings qn)
            {:keys [confidence reason]} (score-row n-callers ds?)]
        {:qn           qn
         :file         (:file row)
         :line         (:line row)
         :reason       reason
         :confidence   confidence
         :caller-count n-callers
         :docstring?   ds?
         :form-type    (some-> (:type row) str)}))))

(defn- enumerate-public-defs
  "The public defn/def rows `scope` DEFINES, as carto rows.

   Enumerates through `scope-defs/project-defs`, which drops forms belonging
   to depended-on namespaces, DECLARATIONS, and vars no one wrote. That last
   class is the one this detector cannot survive without: a defprotocol method
   var is indexed as a public `def`, so without it the detector reports
   \"likely should be private\" about a var on which `^:private` is not a
   thing — a suggestion no reader can act on."
  [scope]
  (->> (rescue [] (scope-defs/project-defs
                   scope
                   {:visibility  "public"
                    :limit       enumerate-limit
                    :form-types  candidate-form-types}))
       (filter candidate-form-type?)
       (remove test-code?)
       vec))

(defn- analyze-rows
  "Analyze candidates with one caller batch and at most one outline per file.
   Updates `progress` after each result so the caller can return useful partial
   output when the wall-clock budget expires."
  [rows scope deadline-ns budget-ms progress cancelled?]
  (let [qns         (mapv :qn rows)
        edge-index  (rescue {:qn->callers {}}
                            (cq/batch-call-edges-by-qn {:qns qns :scope scope}))
        qn->callers (:qn->callers edge-index {})]
    (loop [remaining rows
           docs-by-file {}]
      (cond
        (empty? remaining)
        @progress

        (expired? deadline-ns cancelled?)
        (do (record-partial! budget-ms (count @progress) :classify)
            @progress)

        :else
        (let [row       (first remaining)
              qn        (:qn row)
              callers   (get qn->callers qn [])
              def-ns    (ns-of qn)
              internal? (and def-ns (internal-only? def-ns callers))
              file      (:file row)
              need-docs? (and internal?
                              (string? file)
                              (not (contains? docs-by-file file)))
              docs-by-file' (if need-docs?
                              (assoc docs-by-file file
                                     (rescue {} (read-file/collect-docstrings file)))
                              docs-by-file)
              result    (when internal?
                          (candidate->result row callers
                                             (get docs-by-file' file {})))]
          (when result (swap! progress conj result))
          (recur (next remaining) docs-by-file'))))))

(defn- run-bounded
  [scope budget-ms progress cancelled?]
  (let [deadline-ns (+ (System/nanoTime) (* 1000000 budget-ms))
        rows        (enumerate-public-defs scope)]
    (if (expired? deadline-ns cancelled?)
      (do (record-partial! budget-ms (count @progress) :enumerate)
          @progress)
      (analyze-rows rows scope deadline-ns budget-ms progress cancelled?))))

(defn run-fn
  "Detector entry point. See ns-doc for params/result contract.

   Optional `:timeout-ms` may lower (never raise) the 55s hard ceiling."
  [{:keys [scope timeout-ms]}]
  (let [scope' (str (or scope ""))]
    (if (str/blank? scope')
      []
      (let [budget-ms (effective-budget-ms timeout-ms)
            progress  (atom [])
            cancelled? (atom false)
            task      (future (run-bounded scope' budget-ms progress cancelled?))
            result    (deref task budget-ms ::timeout)]
        (if (= ::timeout result)
          (do
            (reset! cancelled? true)
            (future-cancel task)
            (record-partial! budget-ms (count @progress) :wall-clock)
            @progress)
          (vec result))))))

(defn row->smell
  "Project a detector row to the `:api-bloat` :hive.formula/smell the
   rule-chain consumes. nil when the row lacks a qn/file coordinate or names
   a form type whose visibility cannot be narrowed mechanically.

   The row is coordinate-only: `:source` is acquired later by
   `formulas.hydrate`."
  [{:keys [qn file line caller-count docstring? form-type]}]
  (when (and (string? qn) (string? file)
             (contains? candidate-form-types (str form-type)))
    (cond-> {:kind       :api-bloat
             :qn         qn
             :file       file
             :form-type  (str form-type)
             :docstring? (boolean docstring?)}
      line         (assoc :line line)
      caller-count (assoc :caller-count caller-count))))

;; =============================================================================
;; Registration (top-level side effect, per detector contract)
;; =============================================================================

(core/register!
 :api-bloat
 {:name        "api-bloat"
  :description (str "Public defs (no ^:private / no defn-) where every "
                    "observed caller is in the def's own namespace. "
                    "Distinct from :dead-code — these defs ARE used "
                    "internally, just never exported.")
  :run-fn      #'run-fn
  :footprint   {:ns-pattern-honored? false
                :form-types          candidate-form-types
                :relations           #{:depends-on}
                :params-keys         #{:scope :timeout-ms}}})
