;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.detectors.schema-drift
  "Detector: attached function-schemas whose declared arity has drifted from
   the subject defn's actual arity — the two-sided complement of
   orphaned-schema (SCHEMA-AA-6).

   orphaned-schema catches a schema whose SUBJECT vanished; this catches a
   schema whose subject changed SHAPE: a `(m/=> f [:=> [:cat a b] ret])` still
   declaring 2 args after `f` grew or lost a parameter, so the malli/spec
   contract silently lies about the code.

   Conservative by construction (mirrors `action-algebra.derive`: never
   fabricate). A drift is flagged ONLY when BOTH sides resolve to a concrete
   fixed arity and the counts differ. Everything ambiguous degrades to SILENCE,
   not a false positive:
     - multi-arity defn / malli `[:function …]`
     - variadic params (`&`) or malli variadic cat children (`[:* …]` `[:+ …]`
       `[:? …]`)
     - destructured params (non simple-symbol)
     - spec `:args` that is not a plain `(s/cat …)` (regex ops, aliased specs)
     - a subject with NO defn in the same file (that is orphaned-schema's job)."
  (:require [clojure.string :as str]
            [rewrite-clj.zip :as z]
            [hive-dsl.result :refer [rescue]]
            [hive-carto.carto-editing.attached-schema :as as]
            [hive-carto.carto-editing.queries :as cq]
            [hive-carto.cartography.detectors.core :as core]
            [hive-shape.parse.forms :as pforms]
            [hive-shape.parse.tokens :as ptokens]))

;; =============================================================================
;; Scope + identity helpers (shared shape with orphaned-schema)
;; =============================================================================

(defn- scope-files
  "Distinct source files carto has indexed under `scope`."
  [scope]
  (into #{}
        (keep :file)
        (rescue [] (cq/carto-search {:ns-pattern "" :code-only? true :scope scope :limit 5000}))))

(defn- head-str [{:keys [head-alias head-name]}]
  (str (when head-alias (str head-alias "/")) head-name))

(defn- read-data
  "read-string `text` as pure data (no read-eval). nil on any reader failure —
   the caller then skips (cannot prove drift)."
  [text]
  (rescue nil (binding [*read-eval* false] (read-string text))))

;; =============================================================================
;; Declared arity — the SCHEMA side
;; =============================================================================

(defn- variadic-cat-entry?
  "A malli `:cat`/`:catn` child that makes the arity variable rather than a
   fixed positional (`[:* …]` `[:+ …]` `[:? …]`)."
  [e]
  (and (vector? e) (#{:* :+ :?} (first e))))

(defn- malli-arg-count
  "Fixed positional arg count of a malli function schema `mschema`
   (`[:=> [:cat …] ret]` / `[:=> [:catn …] ret]`), or nil when it is outside
   the fixed-arity subset (multi-arity `:function`, variadic cat, non-cat)."
  [mschema]
  (when (and (vector? mschema) (= :=> (first mschema)))
    (let [cat (second mschema)]
      (when (vector? cat)
        (cond
          (= :cat (first cat))
          (let [entries (rest cat)]
            (when-not (some variadic-cat-entry? entries) (count entries)))

          ;; :catn children are [arg-name schema] pairs
          (= :catn (first cat))
          (let [entries (rest cat)]
            (when-not (some (fn [e] (and (vector? e) (variadic-cat-entry? (second e))))
                            entries)
              (count entries)))

          :else nil)))))

(defn- spec-arg-count
  "Fixed positional arg count of a `(s/fdef subj :args (s/cat k p …) …)` form
   `fdef`, or nil when `:args` is not a plain even `s/cat` (regex ops, aliased
   specs, absent)."
  [fdef]
  (let [m    (rescue nil (apply hash-map (drop 2 fdef)))   ; opts after s/fdef + subj
        args (get m :args)]
    (when (and (seq? args) (= "cat" (some-> (first args) name)))
      (let [pairs (rest args)]
        (when (and (even? (count pairs))
                   (not (some (fn [p] (and (seq? p)
                                           (#{"*" "+" "?" "alt" "&"} (some-> (first p) name))))
                              pairs)))
          (/ (count pairs) 2))))))

(defn- declared-arity
  "Fixed arity a schema satellite `info` ({:head-name :text …}) declares, or
   nil (skip) when it is not a mechanically-countable fixed arity."
  [{:keys [head-name text]}]
  (when-let [form (read-data text)]
    (when (seq? form)
      (case head-name
        "=>"   (malli-arg-count (nth (vec form) 2 nil))
        "fdef" (spec-arg-count form)
        nil))))

;; =============================================================================
;; Actual arity — the DEFN side (same-file subject)
;; =============================================================================

(defn- simple-param?
  "True when arglist param source `s` is a plain positional binding: a bare
   symbol that is not `&` and not a destructuring form."
  [s]
  (let [v (some-> (rescue nil (z/of-string s)) ptokens/safe-sexpr)]
    (boolean (and (simple-symbol? v) (not= '& v)))))

(defn- simple-arg-count
  "Positional param count of an arglist `args` (hive-shape param source
   strings), or nil when variadic (`&`) or destructured (any param that is not
   a simple symbol)."
  [args]
  (when (and (sequential? args) (every? simple-param? args))
    (count args)))

(defn- def-shaped?
  "True when hive-shape classified a form under a def-shaped head (`defn`,
   `defn-`, `defmacro`, any simple `def*`), per parse.tokens/def-form?."
  [form-type]
  (boolean (and (keyword? form-type)
                (ptokens/def-form? (symbol (name form-type))))))

(defn- defn-fixed-arity
  "Fixed arity of the def-shaped form NAMED `subject` in `src`, or nil when the
   subject has no such form here, is multi-arity, variadic, or destructured.

   Resolution is hive-shape's file outline, so a reader-conditional body
   (`.cljc`) is just another node. Nil (silence) when `src` holds MORE THAN ONE
   def-shaped form named `subject`: the outline also surfaces defs nested in
   `(comment …)` / `(when …)` wrappers, and a scratch copy must never decide the
   arity. An ns-qualified `subject` matches nothing — an outline name is always
   the bare declared name."
  [src subject]
  (let [forms   (rescue nil (:forms (pforms/file-outline src)))
        subjs   (filterv (fn [{ftype :type fname :name}]
                           (and (= subject fname) (def-shaped? ftype)))
                         forms)
        arities (when (= 1 (count subjs)) (:arities (first subjs)))]
    (when (= 1 (count arities))
      (simple-arg-count (:args (first arities))))))

(defn- subject-arity
  "Fixed arity of `subject`, counted from its own source.

   nil (silence) whenever the subject cannot be resolved or its arity is not a
   mechanically-countable fixed one — never a guessed number.

   The remote branch reads VERBATIM source: an index snippet keeps only the
   first physical line of a form, so a defn whose arglist sits on line 2 lost
   it and every such subject fell through to silence."
  [scope src link subject subject-qn]
  (if (= :local link)
    (defn-fixed-arity src subject)
    (when subject-qn
      (when-let [content (rescue nil (cq/carto-source {:qn subject-qn :scope scope}))]
        (defn-fixed-arity content subject)))))

;; =============================================================================
;; Per-file findings + dispatcher entry-point
;; =============================================================================

(defn- file-drifts
  "Signature-drift findings for one already-slurped source file `src`.

   The subject qn and the arity it is measured against both come from the
   satellite's OWN resolution against this file's ns form, so a contract
   written `alias/f` is compared with the defn in the aliased namespace rather
   than skipped for having no same-file defn.

   Beyond the canonical five, a row carries the satellite's own coordinates
   and source — `:schema-head`, `:schema-alias`, `:schema-col`,
   `:schema-text`, `:schema-props` — which is what addresses the schema form
   rather than its subject, plus the two arities the drift is measured on."
  [scope file src]
  (let [file-ns  (as/source-ns src)
        arity-of (memoize (fn [link subject subject-qn]
                            (subject-arity scope src link subject subject-qn)))]
    (into []
          (keep (fn [{:keys [subject subject-qn link line col head-alias head-name text props]
                      :as   info}]
                  (let [decl (declared-arity info)
                        act  (when subject-qn (arity-of link subject subject-qn))]
                    (when (and (integer? decl) (integer? act) (not= decl act))
                      (cond-> {:qn           subject-qn
                               :file         file
                               :line         line
                               :subject      subject
                               :schema-arity decl
                               :defn-arity   act
                               :schema-head  head-name
                               :reason       (str "schema drift: (" (head-str info) " " subject
                                                  " …) declares " decl " arg"
                                                  (when (not= 1 decl) "s")
                                                  " but (defn " subject " …) takes " act)
                               :confidence   0.9}
                        head-alias (assoc :schema-alias head-alias)
                        col        (assoc :schema-col col)
                        text       (assoc :schema-text text)
                        props      (assoc :schema-props props)
                        file-ns    (assoc :file-ns file-ns))))))
          (as/all-schemas src))))

(defn row->smell
  "Project a detector row to the `:schema-drift` :hive.formula/smell the
   rule-chain consumes. nil when the row lacks the satellite's own
   coordinates — a repair addresses the SCHEMA form, not the subject, so
   line/col/text are what make the row actionable at all.

   The row is otherwise coordinate-only: the subject's `:source`/`:args` are
   acquired later by `formulas.hydrate`, and are used to re-check the arity
   before any rewrite."
  [{:keys [qn file line schema-col schema-text schema-head schema-arity
           defn-arity subject]}]
  (when (and (string? qn) (string? file) (string? subject)
             (string? schema-text) (not (str/blank? schema-text))
             (contains? #{"=>" "fdef"} (str schema-head))
             (integer? line) (pos? line)
             (integer? schema-col) (pos? schema-col)
             (integer? schema-arity) (integer? defn-arity))
    {:kind         :schema-drift
     :qn           qn
     :file         file
     :line         line
     :subject      subject
     :schema-head  (str schema-head)
     :schema-col   schema-col
     :schema-text  schema-text
     :schema-arity schema-arity
     :defn-arity   defn-arity}))

(defn run-fn
  "Detector entry-point. Enumerates scope source files and flags every
   attached function-schema whose declared arity differs from the subject
   defn's actual arity — the subject's defn being resolved wherever it lives,
   not only in the file that declares the contract.

   `params` honors :scope (str, required). :limit / :min-confidence are applied
   post-hoc by the dispatcher."
  [{:keys [scope]}]
  (let [scope' (when (string? scope) (not-empty (str/trim scope)))]
    (if-not scope'
      []
      (into []
            (mapcat (fn [file]
                      (rescue []
                        (let [src (slurp file)]
                          (when (or (str/includes? src "=>")
                                    (str/includes? src "fdef"))
                            (file-drifts scope' file src))))))
            (scope-files scope')))))

(core/register!
 :schema-drift
 {:name        "schema-drift"
  :description (str "Flag attached (m/=> subj …) / (s/fdef subj …) schemas whose "
                    "declared arity has drifted from the subject defn's actual "
                    "arity — the two-sided complement of orphaned-schema "
                    "(subject changed shape, not vanished).")
  :run-fn      #'run-fn
  :footprint   {:ns-pattern-honored? false
                :form-types          #{}
                :relations           #{}
                :params-keys         #{:scope}}})
