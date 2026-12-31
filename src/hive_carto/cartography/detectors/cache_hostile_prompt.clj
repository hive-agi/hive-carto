;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.detectors.cache-hostile-prompt
  "Cache-hostile prompt detector: flag a prompt template whose VARIABLE part is
   followed by a long block of static text.

   Why this is a defect and not a style
   ------------------------------------
   Every cache a model provider offers keys on a shared PREFIX: explicit
   (Anthropic `cache_control`), automatic (DeepSeek), implicit (Gemini). A
   template shaped

       You are a synthesis agent.
       ## Input Chunks
       %s                      <- the variable part
       ## Output Format ...    <- 1500 chars of static rules
       ## Rules ...

   can never reuse those rules, because they sit behind something that differs
   on every call. A run that makes one call per chunk group re-pays for them
   every time, whatever the provider and whatever marker policy sits on the
   wire. Measured on hive-ingestor, 2026-09-15: five content-kind templates plus
   the connect template shared a two-line prefix; moving the input section to
   the end made the whole instruction block cacheable.

   What it flags
   -------------
   A `def` whose value is a string literal, where:
     1. the string looks like a prompt (`:prompt-shaped` by name or by content),
        AND
     2. at least one `format` placeholder appears, AND
     3. at least `min-tail-chars` of static text follow the LAST placeholder.

   The tail length after the LAST placeholder is the whole measure: it is
   exactly the text that cannot be shared. A template whose placeholders are all
   at the end scores zero and is never reported.

   READ-ONLY. It reads sources and returns rows; it rewrites nothing.

   Emit (per `core/register!` contract, plus extras):
     {:qn :file :line :reason :confidence :tail-chars :placeholders :excerpt}"
  (:require [clojure.string :as str]
            [malli.core :as m]
            [rewrite-clj.zip :as z]
            [hive-carto.carto-editing.queries :as cq]
            [hive-carto.cartography.detectors.core :as core]
            [hive-dsl.result :refer [rescue]]))

;; =============================================================================
;; Thresholds
;; =============================================================================

(def ^:private default-min-tail-chars
  "Static characters after the last placeholder before a template is reported.
   200 chars is roughly 50 tokens: below that the waste is noise, above it the
   text is a rules block that wanted to be a prefix."
  200)

(def ^:private saturation-tail-chars
  "Tail length at which confidence saturates. A 2000-char unshareable tail is
   as certain as the detector can be."
  2000)

(def ^:private placeholder-pattern
  "`format` placeholders. `%%` is an escaped percent and is NOT a placeholder."
  #"%(?:s|d|n|f|,d|\.\d+f)")

(def ^:private prompt-name-pattern
  #"(?i)prompt|template|instruction|system|preset|charge|persona")

(def ^:private prompt-content-pattern
  "Shapes that mark a string as addressed to a model rather than to a log."
  #"(?i)you are (?:a|an|the|extracting)|^##? |\n##? |return only|json object|your task|step[- ]by[- ]step")

;; =============================================================================
;; Output schema (malli)
;; =============================================================================

(def finding-schema
  [:map {:closed false}
   [:qn           :string]
   [:file         [:maybe :string]]
   [:line         [:maybe :int]]
   [:reason       :string]
   [:confidence   [:and number? [:>= 0.0] [:<= 1.0]]]
   [:tail-chars   :int]
   [:placeholders :int]
   [:excerpt      :string]])

(def output-schema
  [:vector finding-schema])

(defn valid-output?
  "True when `rows` conforms to `output-schema`."
  [rows]
  (m/validate output-schema rows))

;; =============================================================================
;; Classification (pure)
;; =============================================================================

(defn prompt-shaped?
  "True when this def is plausibly a model-facing template: its NAME says so, or
   its text reads like something addressed to a model. Both are cheap and the
   pair keeps SQL, log formats and URL templates out of the report."
  [short-name s]
  (boolean (or (and short-name (re-find prompt-name-pattern (str short-name)))
               (re-find prompt-content-pattern s))))

(defn tail-after-last-placeholder
  "The static text that follows the LAST placeholder in `s`. This is precisely
   the span no provider can serve from cache. Empty when there is no
   placeholder, or when the last one ends the string."
  [s]
  (let [m (re-matcher placeholder-pattern s)]
    (loop [end nil]
      (if (.find m)
        (recur (.end m))
        (if end (subs s end) "")))))

(defn placeholder-count
  "How many `format` placeholders `s` carries."
  [s]
  (count (re-seq placeholder-pattern s)))

(defn- significant-tail
  "Tail with whitespace collapsed away, so indentation does not inflate it."
  [tail]
  (-> tail (str/replace #"\s+" " ") str/trim))

(defn confidence-of
  "Scales with the unshareable tail, from 0.5 at the threshold to 1.0 at
   saturation. A detector that cannot tell how bad it is reports 0.5."
  [tail-chars]
  (let [span (double (- saturation-tail-chars default-min-tail-chars))
        over (double (- tail-chars default-min-tail-chars))]
    (double (min 1.0 (+ 0.5 (* 0.5 (/ (max 0.0 over) span)))))))

(defn- excerpt
  "The first line of the unshareable tail, which is usually the heading that
   should have been part of the prefix."
  [tail]
  (let [flat (significant-tail tail)]
    (if (> (count flat) 160) (str (subs flat 0 160) "...") flat)))

(defn classify
  "A finding for one string-valued def, or nil when the template is fine.

   `row` is {:qn :file :line}, `short-name` the def's own name, `s` its string."
  [row short-name s {:keys [min-tail-chars] :or {min-tail-chars default-min-tail-chars}}]
  (let [tail  (tail-after-last-placeholder s)
        flat  (significant-tail tail)
        chars (count flat)]
    (when (and (>= chars min-tail-chars)
               (prompt-shaped? short-name s))
      {:qn           (:qn row)
       :file         (:file row)
       :line         (:line row)
       :reason       (str "Cache-hostile prompt: " chars " chars of static text sit "
                          "AFTER the last placeholder, so no provider can share them "
                          "between calls. Move the variable section to the END.")
       :confidence   (confidence-of chars)
       :tail-chars   chars
       :placeholders (placeholder-count s)
       :excerpt      (excerpt tail)})))

;; =============================================================================
;; Reading string-valued defs (one parse per file)
;; =============================================================================

(defn- def-form?
  [zloc]
  (and (= :list (z/tag zloc))
       (contains? #{'def 'def-} (rescue nil (z/sexpr (z/down zloc))))))

(defn- children
  "Every non-whitespace child of `zloc`, left to right."
  [zloc]
  (loop [z (z/down zloc), acc []]
    (if (nil? z)
      acc
      (recur (z/right z) (conj acc z)))))

(def waiver-key
  "Metadata that declares a template's placeholders to be RUN parameters, not
   per-call ones.

   The detector measures static text behind a placeholder, and cannot tell a
   per-document value from a knob that is fixed for a whole run. A max-depth or
   a model name substituted once per run leaves the string byte-identical across
   every call of that run, which is exactly what a cache needs. Marking the def
   `^{:prompt/run-parameter true}` says so, and is greppable evidence that a
   human judged it rather than the detector guessing."
  :prompt/run-parameter)

(defn- string-def
  "`[short-name string meta]` when `zloc` is a def whose VALUE is a string
   literal.

   The value is the LAST child, so a `(def x \"doc\" \"value\")` reports the
   value and not the docstring."
  [zloc]
  (when (def-form? zloc)
    (let [cs (children zloc)]
      (when (>= (count cs) 3)
        (let [nm  (rescue nil (z/sexpr (second cs)))
              val (rescue nil (z/sexpr (last cs)))]
          (when (and (symbol? nm) (string? val))
            [(name nm) val (meta nm)]))))))

(defn collect-string-defs
  "`{short-name -> {:text string :meta m}}` for every string-valued def in
   `file`. One parse. A file that cannot be parsed contributes nothing rather
   than throwing."
  [file]
  (rescue {}
          (loop [z (z/of-string (slurp file)), acc {}]
            (if (nil? z)
              acc
              (recur (z/right z)
                     (if-let [[nm s m] (string-def z)]
                       (assoc acc nm {:text s :meta m})
                       acc))))))

;; =============================================================================
;; Source seam (DIP)
;; =============================================================================

(defprotocol PromptSource
  "The read seam: enumerate forms in a scope, and pull a file's string defs."
  (enumerate-forms [this scope]
    "Carto-search hit rows `[{:qn :file :line :type ...} ...]` for `scope`.")
  (string-defs-for-file [this file]
    "Map `{short-name -> string}` for one `file` (ONE parse)."))

(defrecord CartoPromptSource []
  PromptSource
  (enumerate-forms [_ scope]
    (rescue []
            (cq/carto-search {:ns-pattern "" :code-only? true :scope scope :limit 5000})))
  (string-defs-for-file [_ file]
    (collect-string-defs file)))

(def default-source
  "Production source: carto-search enumeration plus a per-file parse."
  (->CartoPromptSource))

;; =============================================================================
;; run-fn
;; =============================================================================

(defn- short-name-of
  [qn]
  (let [s (str qn)
        i (str/last-index-of s "/")]
    (if i (subs s (inc i)) s)))

(defn run-fn
  "Detector entry-point. See the ns docstring for what counts as hostile.

   `params` keys honored: :scope (str, required), :min-tail-chars. The
   dispatcher applies :limit / :min-confidence post-hoc.

   A def marked `^{:prompt/run-parameter true}` is skipped: its placeholders are
   knobs fixed for a whole run, so the text IS stable across the calls that
   matter (see `waiver-key`).

   The 2-arity injects a `PromptSource` seam; the 1-arity uses
   `default-source`."
  ([params] (run-fn params default-source))
  ([{:keys [scope] :as params} src]
   (let [scope' (when (string? scope) (not-empty (str/trim scope)))]
     (if-not scope'
       []
       (let [rows    (enumerate-forms src scope')
             by-file (group-by :file rows)]
         (->> (for [[file frows] by-file
                    :let  [defs (string-defs-for-file src file)]
                    row   frows
                    :let  [nm      (short-name-of (:qn row))
                           entry   (get defs nm)
                           text    (:text entry)
                           waived? (true? (get (:meta entry) waiver-key))
                           finding (when (and (string? text) (not waived?))
                                     (classify row nm text params))]
                    :when finding]
                finding)
              (sort-by (comp - :confidence))
              vec))))))

;; =============================================================================
;; Registration (top-level side effect, per detector contract)
;; =============================================================================

(core/register!
 :cache-hostile-prompt
 {:name        "cache-hostile-prompt"
  :description (str "Flag prompt templates whose variable section is followed "
                    "by a long static block, so no provider can serve that "
                    "block from cache. Read-only; the fix is to move the "
                    "variable section to the end.")
  :run-fn      #'run-fn
  :footprint   {:ns-pattern-honored? false
                :form-types          #{"def"}
                :relations           #{}
                :params-keys         #{:scope :min-tail-chars}}})
