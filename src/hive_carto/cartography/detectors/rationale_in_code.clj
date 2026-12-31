;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.detectors.rationale-in-code
  "Rationale-in-code detector — flag docstrings that carry WHY/rationale
   which the rationale-in-memory axiom says belongs in hive memory.

   READ-ONLY analysis. It does NOT harvest into memory or strip code — the
   harvest+strip sweep is a separate, form-rewriting concern.

   Algorithm
   ---------
   1. Enumerate every def in `:scope` (the `RationaleSource` seam).
   2. For each source file, pull `{short-name -> docstring}` in ONE
      structural outline (`read-file/collect-docstrings`) — one parse per
      file, not per form.
   3. Classify each form's docstring against confidence-weighted signal
      classes (see `signal-rules`): why-markers, bug-narrative, provenance
      (date/sha/attribution), design-pattern narration, prose-heavy shape,
      ASCII diagrams.
   4. Confidence is the noisy-or of the matched signal weights.

   Emit (per `core/register!` contract, plus extras):
     {:qn :file :line :reason :confidence :form-type :signals :excerpt}

   `:prose-heavy` is a confidence BOOSTER, never a standalone trigger: a
   finding is emitted only when at least one content signal fires. Terse
   contracts, hard constraints the code cannot show, and malli/spec docs
   carry no such marker and are left unflagged.

   The detector tolerates missing carto-store data: an empty scope yields
   `[]` rather than throwing."
  (:require [clojure.string :as str]
            [malli.core :as m]
            [hive-carto.carto-editing.queries :as cq]
            [hive-carto.carto-editing.read-file :as read-file]
            [hive-carto.cartography.detectors.core :as core]
            [hive-dsl.result :refer [rescue]]))

;; =============================================================================
;; Signal classes (OCP rule-chain — add a class by conj'ing a rule)
;; =============================================================================

(def ^:private prose-line-threshold
  "Docstring line count at or above which the `:prose-heavy` shape trips."
  8)

(def ^:private signal-rules
  "Ordered rule-chain. Each rule: {:signal kw :weight [0,1] :match (fn [doc
   line-count] -> truthy)}. `:weight` is the rule's marginal contribution to
   the noisy-or confidence. Adding a signal class is a conj, not an edit."
  [{:signal :why-marker  :weight 0.5
    :match  (fn [doc _]
              (boolean
               (re-find #"(?i)\b(?:because|why|the reason|rationale|we chose|instead of|was chosen|turned out|it bit us|historically|originally)\b"
                        doc)))}
   {:signal :bug-narrative :weight 0.6
    :match  (fn [doc _]
              (boolean
               (re-find #"(?i)\b(?:the bug|root cause|incident|regression|used to|previously|before this|silently)\b"
                        doc)))}
   {:signal :provenance :weight 0.45
    :match  (fn [doc _]
              (boolean
               (or (re-find #"\b\d{4}-\d{2}-\d{2}\b" doc)              ; ISO date
                   (re-find #"\b(?=[0-9a-f]*\d)[0-9a-f]{7,40}\b" doc)  ; commit sha (>=1 digit)
                   (re-find #"\bper [A-Z][a-z]+" doc)                  ; "per <Name>"
                   (re-find #"(?i)\b(?:see decision|verified)\b" doc))))}
   {:signal :design-narration :weight 0.4
    :match  (fn [doc _]
              (boolean
               (or (re-find #"\b(?:CPPB|SOLID|DIP|Stratified|COLLECT/PROMOTE/BOUNDARY)\b" doc)
                   (re-find #"(?i)\b(?:this is the seam|the whole point)\b" doc))))}
   {:signal :prose-heavy :weight 0.3
    :match  (fn [_ line-count] (>= line-count prose-line-threshold))}
   {:signal :ascii-diagram :weight 0.5
    :match  (fn [doc _]
              (boolean
               (or (re-find #"[─-╿]" doc)                 ; box-drawing
                   (re-find #"[-=]{8,}" doc)                        ; long rule
                   (re-find #"(?m)^\s*[|+].*[|+]\s*$" doc))))}])     ; boxed row

(def ^:private weight-by-signal
  (into {} (map (juxt :signal :weight)) signal-rules))

(def ^:private trigger-signals
  "Signals that on their own justify a finding. `:prose-heavy` is excluded —
   it only boosts confidence once a content signal already fired."
  (into #{} (comp (map :signal) (remove #{:prose-heavy})) signal-rules))

;; =============================================================================
;; Output schema (malli)
;; =============================================================================

(def signal-key
  "Malli enum of the recognized signal keywords."
  (into [:enum] (map :signal) signal-rules))

(def finding-schema
  "Malli schema for one rationale-in-code finding row."
  [:map {:closed false}
   [:qn         :string]
   [:file       [:maybe :string]]
   [:line       [:maybe :int]]
   [:reason     :string]
   [:confidence [:and number? [:>= 0.0] [:<= 1.0]]]
   [:form-type  [:maybe :string]]
   [:signals    [:set signal-key]]
   [:excerpt    :string]])

(def output-schema
  "Malli schema for the detector's whole result vector."
  [:vector finding-schema])

(defn valid-output?
  "True when `rows` conforms to `output-schema`."
  [rows]
  (m/validate output-schema rows))

;; =============================================================================
;; Classification (pure)
;; =============================================================================

(defn detect-signals
  "Return the set of signal keywords `doc` trips (empty set when clean)."
  [doc]
  (if (str/blank? doc)
    #{}
    (let [line-count (count (str/split-lines doc))]
      (into #{}
            (keep (fn [{:keys [signal match]}]
                    (when (match doc line-count) signal)))
            signal-rules))))

(defn confidence-of
  "Noisy-or combination of the matched signal weights, clamped to [0,1].
   Empty signal set -> 0.0."
  [signals]
  (double
   (min 1.0
        (reduce (fn [acc s] (+ acc (* (- 1.0 acc) (get weight-by-signal s 0.0))))
                0.0
                signals))))

(defn- triggering?
  "True when `signals` contains at least one non-`:prose-heavy` signal."
  [signals]
  (boolean (some trigger-signals signals)))

(defn- excerpt
  "Whitespace-collapsed, length-capped preview of `doc` for the finding row."
  [doc]
  (let [flat (-> doc str/trim (str/replace #"\s+" " "))]
    (if (> (count flat) 200)
      (str (subs flat 0 200) "…")
      flat)))

(defn- reason-of
  [signals]
  (str "Rationale-in-code ("
       (str/join ", " (map name (sort signals)))
       ") — harvest to hive memory, leave a one-line contract."))

(defn classify
  "Return a finding map for `row`+`doc`, or nil when `doc` trips no content
   signal. `row` is a carto-search hit {:qn :file :line :type ...}."
  [row doc]
  (let [signals (detect-signals doc)]
    (when (triggering? signals)
      {:qn         (:qn row)
       :file       (:file row)
       :line       (:line row)
       :reason     (reason-of signals)
       :confidence (confidence-of signals)
       :form-type  (some-> (:type row) str)
       :signals    signals
       :excerpt    (excerpt doc)})))

;; =============================================================================
;; Source seam (DIP)
;; =============================================================================

(defprotocol RationaleSource
  "The read seam for the scan: enumerate forms, and pull a file's docstrings
   in one structural parse."
  (enumerate-forms [this scope]
    "Carto-search hit rows `[{:qn :file :line :type ...} ...]` for `scope`.")
  (docstrings-for-file [this file]
    "Map `{short-name -> docstring}` for one `file` (ONE outline parse)."))

(defrecord CartoRationaleSource []
  RationaleSource
  (enumerate-forms [_ scope]
    (rescue []
            (cq/carto-search {:ns-pattern "" :code-only? true :scope scope :limit 5000})))
  (docstrings-for-file [_ file]
    (rescue {} (read-file/collect-docstrings file))))

(def default-source
  "Production source: carto-search enumeration + per-file docstring outline."
  (->CartoRationaleSource))

;; =============================================================================
;; run-fn
;; =============================================================================

(defn run-fn
  "Detector entry-point. See ns docstring for algorithm + signal classes.

   `params` keys honored: :scope (str, required), :limit, :min-confidence.
   The dispatcher applies :limit / :min-confidence post-hoc.

   The 2-arity injects a `RationaleSource` seam; the 1-arity uses
   `default-source`. Docstrings are collected once per file."
  ([params] (run-fn params default-source))
  ([{:keys [scope]} src]
   (let [scope' (when (string? scope) (not-empty (str/trim scope)))]
     (if-not scope'
       []
       (let [rows    (enumerate-forms src scope')
             by-file (group-by :file rows)]
         (->> (for [[file frows] by-file
                    :let  [docs (docstrings-for-file src file)]
                    row   frows
                    :let  [doc     (get docs (read-file/qn->short-name (:qn row)))
                           finding (when (and (string? doc) (seq doc))
                                     (classify row doc))]
                    :when finding]
                finding)
              (sort-by (comp - :confidence))
              vec))))))

;; =============================================================================
;; Registration (top-level side effect, per detector contract)
;; =============================================================================

(core/register!
 :rationale-in-code
 {:name        "rationale-in-code"
  :description (str "Flag docstrings/comments carrying WHY/rationale that "
                    "belongs in hive memory (why-markers, bug narrative, "
                    "provenance, design narration, prose>>code, ASCII "
                    "diagrams). Read-only; suggests harvest to memory.")
  :run-fn      #'run-fn
  :footprint   {:ns-pattern-honored? false
                :form-types          #{"defn" "defn-" "def" "defmulti"
                                       "defprotocol" "defmethod" "defrecord"
                                       "deftype" "ns"}
                :relations           #{}
                :params-keys         #{:scope}}})
