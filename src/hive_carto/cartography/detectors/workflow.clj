;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.detectors.workflow
  "Source-embedded HWF2 workflow detector — enumerate the method verbs each
   workflow WRITTEN IN SOURCE references, so a which-workflows-use-<verb>
   question can be answered structurally from the carto snippet store.

   Scope: HWF2 workflows are normally authored at RUNTIME from EDN and
   registered via hive-workflows.mcp/register — those are not code and never
   appear here (their which-uses is answered by KG-memory verb tags). This
   detector covers only workflows EMBEDDED in source: a form that either
     (a) calls a method combinator — forge-belt* / saa* / dag-wave*, each
         sugar for one fixed :method/* verb, or
     (b) calls call* with a literal {:verb :method/<name>} arg map.

   Run-fn contract: see hive-carto.cartography.detectors.core. Emits one
   canonical row per (source-form, verb) pair.

   Algorithm
   ---------
   1. For each combinator constructor qn (carrier + ir re-export), fetch
      callers via cq/carto-callers. Each caller that is not itself one of the
      lib's own constructor defs references the combinator's fixed verb.
   2. For each call* constructor qn, fetch callers; parse each caller's source
      (cq/carto-definition -> :content) and collect every :method/* keyword
      literal it contains.
   3. Dedup into one row per (caller-qn, verb).

   Tolerates missing carto data: an unscanned or empty scope yields []."
  (:require [clojure.string :as str]
            [hive-carto.carto-editing.queries :as cq]
            [hive-carto.cartography.detectors.core :as core]
            [rewrite-clj.zip :as z]
            [hive-dsl.result :refer [rescue]]))

;; =============================================================================
;; Constants — the verb-emitting authoring surface
;; =============================================================================

(def ^:private combinator->verb
  "Method-combinator short-name -> the fixed :method/* verb it emits."
  {"forge-belt*" :method/forge-belt
   "saa*"        :method/saa
   "dag-wave*"   :method/dag-wave})

(def ^:private combinator-qns
  "Fully-qualified combinators (carrier + ir re-export). A caller of one of
   these references the mapped verb."
  ["hive-workflows.ir.ops/forge-belt*" "hive-workflows.ir/forge-belt*"
   "hive-workflows.ir.ops/saa*"        "hive-workflows.ir/saa*"
   "hive-workflows.ir.ops/dag-wave*"   "hive-workflows.ir/dag-wave*"])

(def ^:private call-qns
  "call* constructors (carrier + re-exports). A caller may pass a literal
   {:verb :method/<name>} — parsed from source."
  ["hive-spi.workflow.ast/call*"
   "hive-workflows.ir.ops/call*"
   "hive-workflows.ir/call*"])

(def ^:private self-constructor-names
  "Short-names of the lib's OWN authoring-surface defs/re-exports. A caller
   whose own short-name is one of these is a constructor definition, not a
   workflow use — excluded."
  #{"forge-belt*" "saa*" "dag-wave*" "call*"
    "seq*" "par*" "gate*" "loop*" "let*" "pure*"})

;; =============================================================================
;; Pure helpers
;; =============================================================================

(defn short-name
  "Name segment of a qualified name 'ns/name' (whole string when no '/')."
  [qn]
  (let [s (str qn)]
    (if-let [i (str/last-index-of s "/")]
      (subs s (inc i))
      s)))

(defn self-constructor?
  "True when `qn` is one of the lib's own authoring-surface constructor defs."
  [qn]
  (contains? self-constructor-names (short-name qn)))

(defn method-verb?
  "True when `x` is a keyword in the `method` namespace (a :method/* verb)."
  [x]
  (and (keyword? x) (= "method" (namespace x))))

(defn method-verbs-in-source
  "Every distinct :method/* keyword literal in `content`, as a set. Parses via
   rewrite-clj (never regex over code). nil/blank -> #{}."
  [content]
  (if-not (and (string? content) (seq content))
    #{}
    (rescue #{}
      (loop [zloc (z/of-string content)
             acc  #{}]
        (if (or (nil? zloc) (z/end? zloc))
          acc
          (let [v    (when (= :token (z/tag zloc)) (rescue nil (z/sexpr zloc)))
                acc' (if (method-verb? v) (conj acc v) acc)]
            (recur (z/next zloc) acc')))))))

(defn rows->candidates
  "Pure: dedup (caller-qn, verb) reference rows into canonical detector rows.

   Each input row: {:caller-qn :file :line :verb :via}. Output rows carry the
   five mandatory keys (:qn :file :line :reason :confidence) plus :verb, sorted
   by :confidence DESC."
  [rows]
  (->> rows
       (group-by (juxt :caller-qn :verb))
       (map (fn [[[qn verb] grp]]
              (let [{:keys [file line via]} (first grp)]
                {:qn         qn
                 :file       file
                 :line       line
                 :reason     (format "Source-embedded workflow '%s' references method verb %s (via %s)."
                                     (short-name qn) verb (name via))
                 :confidence (if (= via :call*) 0.7 0.6)
                 :verb       verb})))
       (sort-by :confidence >)
       vec))

;; =============================================================================
;; Carto bridges (each guards against missing carto data)
;; =============================================================================

(defn- callers-of
  "carto-callers rows for `qn` in `scope`, error-suppressed, with the lib's
   own constructor defs removed."
  [qn scope]
  (->> (rescue [] (cq/carto-callers {:qn qn :scope scope}))
       (remove #(self-constructor? (:qn %)))
       vec))

(defn- definition-content
  "Verbatim source of `qn` in `scope`, or nil.

   Read from disk: this detector collects `:method/*` keyword literals from a
   caller's BODY, which the index snippet drops."
  [qn scope]
  (rescue nil
    (cq/carto-source {:qn qn :scope scope})))

(defn- combinator-rows
  "Reference rows for combinator-verb usage: each non-self caller of a
   combinator qn, tagged with the combinator's fixed verb."
  [scope]
  (vec
   (for [cqn  combinator-qns
         :let [verb (combinator->verb (short-name cqn))]
         row  (callers-of cqn scope)]
     {:caller-qn (:qn row) :file (:file row) :line (:line row)
      :verb verb :via :combinator})))

(defn- call-rows
  "Reference rows for call* literal-verb usage: parse each non-self caller's
   source for :method/* verb literals."
  [scope]
  (vec
   (for [cqn  call-qns
         row  (callers-of cqn scope)
         verb (method-verbs-in-source (definition-content (:qn row) scope))]
     {:caller-qn (:qn row) :file (:file row) :line (:line row)
      :verb verb :via :call*})))

;; =============================================================================
;; run-fn
;; =============================================================================

(defn run-fn
  "Detector entry-point. See ns docstring for algorithm + scoring.

   `params` keys honored: :scope (str, required). :limit/:min-confidence are
   applied post-hoc by the dispatcher."
  [{:keys [scope]}]
  (let [scope' (when (string? scope) (not-empty (str/trim scope)))]
    (if-not scope'
      []
      (rows->candidates (concat (combinator-rows scope')
                                (call-rows scope'))))))

;; =============================================================================
;; Registration (top-level side effect, per detector contract)
;; =============================================================================

(core/register!
 :workflow
 {:name        "workflow"
  :description (str "Enumerate the :method/* verbs each SOURCE-EMBEDDED HWF2 "
                    "workflow references (calls to forge-belt*/saa*/dag-wave* "
                    "or a literal {:verb :method/x} in call*). The carto half "
                    "of which-workflows-use-<verb>; the runtime-EDN half is "
                    "answered by KG-memory verb tags.")
  :run-fn      #'run-fn
  :footprint   {:ns-pattern-honored? false
                :form-types          #{"defn" "def" "defworkflow"}
                :relations           #{:depends-on}
                :params-keys         #{:scope}}})
