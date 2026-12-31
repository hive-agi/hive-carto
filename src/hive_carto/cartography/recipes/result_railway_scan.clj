;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.recipes.result-railway-scan
  "Scanner for the `result-railway` recipe: find hand-built error LADDERS that
   `hive-dsl.result` already expresses as a railway (`let-ok`, `ok->`,
   `try-effect`).

   `try-catch-to-hive-dsl` converts ONE `try/catch`. This recipe never reports
   a single one: its subject is the REPETITION, where a function threads failure
   by hand through several steps.

   ## Kinds (all REVIEW-ONLY, no `:new-body`)

     :sequential-try-catch  0.6
       Two or more `try` forms that carry a `catch`, in ONE arity, neither
       inside the other. Each step decides its own failure; `let-ok` over
       `try-effect*` steps decides it once.

     :nested-try            0.6
       A `try` inside a `catch` clause: the error path has its own error path.
       A `rescue`/`guard` fallback or an `err` Result flattens it.

     :nil-check-ladder      0.6
       Two or more nil guards in ONE arity: `(if (nil? x) ...)`,
       `(when (nil? x) ...)`, `(if-not x ...)`, `(when-not x ...)`. Each guard is
       a hand-written short-circuit `let-ok` or `some->` performs once.

   A defn can carry several kinds; the hit reports the strongest by the order
   above and lists every kind found under `:details :kinds`.

   ## Why no `:new-body`

   The mapping is not local. Which binding order `let-ok` takes, which error
   category each step returns, and whether callers expect an exception or a
   Result are the author's decisions, and changing the return shape changes
   every caller. The reason names the target macro with the form's own binding
   symbols so the reviewer starts from their code.

   ## Arity rule

   Counting is PER ARITY. Two `try` forms in two different arities are two
   single `try` forms, not a ladder. `scan-source` is pure; `scan-file` is the
   IO wrapper `recipes.core/run-recipe` dispatches to."
  (:require [clojure.string :as str]
            [hive-dsl.result :as r]
            [hive-shape.parse.forms :as forms]
            [malli.core]
            [rewrite-clj.zip :as z]))

;; =============================================================================
;; Constants
;; =============================================================================

(def ladder-confidence
  "Confidence of every result-railway hit. Review band, well under the apply
   pipeline's 0.85 auto-approve threshold, and the suggestion carries no body."
  0.6)

(def min-ladder
  "Smallest count of steps that makes a ladder. One step is a single
   try/catch or a single guard, which another recipe or plain code owns."
  2)

(def ^:private defn-form-types
  "The form types `hive-shape.parse.forms/file-outline` reports for a fn
   definition."
  #{:defn :defn-})

(def ^:private nil-guard-heads
  "Guard heads that short-circuit on a nil-ish test."
  '#{if when if-not when-not})

;; =============================================================================
;; Pure: reading
;; =============================================================================

(defn read-form
  "The sexpr of the first top-level form in `form-text`, or nil when it does
   not parse. Uses rewrite-clj so `::kw` and reader conditionals read without a
   namespace context."
  [form-text]
  (r/rescue nil (z/sexpr (z/of-string (str form-text)))))

(defn head
  "The head symbol of `x` when it is a list with a symbol head, else nil."
  [x]
  (when (and (seq? x) (symbol? (first x))) (first x)))

(defn- head-named?
  "True when `x` is a list whose head symbol's NAME is `n` (namespace ignored,
   so `clojure.core/try` reads as `try`)."
  [n x]
  (= n (some-> (head x) name)))

;; =============================================================================
;; Pure: arities
;; =============================================================================

(defn arity-bodies
  "The bodies of a `defn` sexpr, one vector of forms per arity.

   Skips the name, an optional docstring and an optional attr-map; then either
   a param vector (single arity: the rest is the body) or one list per arity
   (each a param vector followed by its body)."
  [defn-sexpr]
  (let [after-name (drop 2 defn-sexpr)
        tail       (drop-while #(or (string? %) (map? %)) after-name)]
    (cond
      (vector? (first tail)) [(vec (rest tail))]
      :else                  (into []
                                   (keep (fn [a] (when (and (seq? a) (vector? (first a)))
                                                   (vec (rest a)))))
                                   tail))))

;; =============================================================================
;; Pure: tree walks
;; =============================================================================

(defn try-with-catch?
  "True when `x` is a `try` form holding at least one `catch` clause."
  [x]
  (and (head-named? "try" x)
       (boolean (some #(head-named? "catch" %) (rest x)))))

(defn outermost-tries
  "Every `try-with-catch?` form in `forms` that is not inside another one.
   Nested tries are `nested-tries`' subject, not a sequence."
  [forms]
  (letfn [(walk [x]
            (cond
              (try-with-catch? x) [x]
              (coll? x)           (mapcat walk x)
              :else               []))]
    (vec (mapcat walk forms))))

(defn nested-tries
  "Every `try` form that sits inside a `catch` clause of another `try`,
   anywhere in `forms`."
  [forms]
  (letfn [(in-catch [x]
            (cond
              (head-named? "try" x) (into [x] (mapcat in-catch (rest x)))
              (coll? x)             (mapcat in-catch x)
              :else                 []))
          (walk [x]
            (cond
              (head-named? "catch" x) (mapcat in-catch (drop 3 x))
              (coll? x)               (mapcat walk x)
              :else                   []))]
    (vec (mapcat walk forms))))

(defn nil-guard
  "The symbol a nil guard tests, or nil when `x` is not one.

     (if (nil? s) ...)  (when (nil? s) ...)   -> s
     (if-not s ...)     (when-not s ...)      -> s"
  [x]
  (when-let [h (head x)]
    (when (contains? nil-guard-heads (symbol (name h)))
      (let [test (second x)]
        (cond
          (and (#{"if" "when"} (name h)) (head-named? "nil?" test) (symbol? (second test)))
          (second test)

          (and (#{"if-not" "when-not"} (name h)) (symbol? test))
          test

          :else nil)))))

(defn nil-guards
  "The tested symbols of every nil guard in `forms`, in source order."
  [forms]
  (letfn [(walk [x]
            (let [g (nil-guard x)]
              (concat (when g [g])
                      (when (coll? x) (mapcat walk x)))))]
    (vec (mapcat walk forms))))

;; =============================================================================
;; Pure: classification
;; =============================================================================

(defn arity-findings
  "The ladder kinds present in ONE arity body, with their evidence.
   -> {:sequential-try-catch n :nested-try n :nil-check-ladder [sym ...]}
   holding only the kinds that reached the threshold."
  [body]
  (let [tries   (count (outermost-tries body))
        nested  (count (nested-tries body))
        guards  (nil-guards body)]
    (cond-> {}
      (<= min-ladder tries)          (assoc :sequential-try-catch tries)
      (pos? nested)                  (assoc :nested-try nested)
      (<= min-ladder (count guards)) (assoc :nil-check-ladder (vec guards)))))

(def ^:private kind-order
  "Strongest kind first: the one a hit is named after."
  [:sequential-try-catch :nested-try :nil-check-ladder])

(defn classify
  "Classify a defn sexpr. Returns {:kind :confidence :details} for the
   strongest ladder kind found in any single arity, or nil when no arity holds
   a ladder."
  [defn-sexpr]
  (let [findings (->> (arity-bodies defn-sexpr)
                      (map arity-findings)
                      (apply merge-with (fn [a b] (if (number? a) (max a b) (into a b))))
                      (#(or % {})))
        kinds    (filterv #(contains? findings %) kind-order)]
    (when (seq kinds)
      {:kind       (first kinds)
       :confidence ladder-confidence
       :details    (assoc findings :kinds kinds)})))

;; =============================================================================
;; Pure: suggestion
;; =============================================================================

(defn- guard-symbols
  "One-line rendering of the guarded symbols, distinct, in source order."
  [syms]
  (str/join " " (distinct (map str syms))))

(defn suggest
  "Review-only suggestion. `:new-body` is ALWAYS nil: switching a function to a
   Result railway changes its return shape, so every caller is involved."
  [{:keys [kind confidence details]}]
  (when kind
    {:new-body   nil
     :confidence confidence
     :kind       kind
     :reason
     (str "result-railway: "
          (case kind
            :sequential-try-catch
            (str (:sequential-try-catch details) " try/catch steps in one arity; "
                 "bind each step with (let-ok [x (try-effect* :step/x ...)] ...) "
                 "so failure is decided once")
            :nested-try
            (str (:nested-try details) " try inside a catch clause; "
                 "return an (err ...) Result from the handler, or a rescue/guard "
                 "fallback, instead of a second error path")
            :nil-check-ladder
            (str "nil guards on " (guard-symbols (:nil-check-ladder details))
                 "; thread them with some-> or bind them with let-ok"))
          ". REVIEW: the return shape changes for every caller."
          (when (< 1 (count (:kinds details)))
            (str " Also found: "
                 (str/join ", " (map name (rest (:kinds details)))) ".")))}))

;; =============================================================================
;; Pure: scan
;; =============================================================================

(defn- hit-for
  "One hit for an outline row, or nil when its defn holds no ladder."
  [file {:keys [type line col body-str] :as row}]
  (when (and (contains? defn-form-types type) body-str)
    (when-let [cls (some-> (read-form body-str) classify)]
      {:file           file
       :line           line
       :col            (or col 1)
       :old-body-str   body-str
       :enclosing-fn   (:name row)
       :classification cls
       :suggestion     (suggest cls)})))

(defn scan-source
  "Pure: walk the defns of `source-str` and return a vec of review-only
   result-railway candidates. `:file` threads a path onto each hit. Returns []
   for unparseable or blank source."
  [source-str & {:keys [file]}]
  (or (r/rescue
       []
       (->> (:forms (forms/file-outline source-str))
            (keep #(hit-for file %))
            vec))
      []))

;; =============================================================================
;; IO: file -> hits (recipes.core/run-recipe dispatch target)
;; =============================================================================

(defn scan-file
  "Read `file`, run `scan-source` over it.
   Input:  {:file str}
   Output: vec of hit maps, or {:error str} when unreadable."
  [{:keys [file]}]
  (if (str/blank? (str file))
    {:error "result-railway scan-file: missing :file param"}
    (if-let [src (r/rescue nil (slurp file))]
      (scan-source src :file file)
      {:error (str "Unreadable file: " file)})))

;; =============================================================================
;; Contracts
;; =============================================================================

(malli.core/=> arity-bodies [:=> [:cat [:sequential :any]] [:vector [:vector :any]]])

(malli.core/=> try-with-catch? [:=> [:cat :any] :boolean])

(malli.core/=> outermost-tries [:=> [:cat [:sequential :any]] [:vector :any]])

(malli.core/=> nested-tries [:=> [:cat [:sequential :any]] [:vector :any]])

(malli.core/=> nil-guards [:=> [:cat [:sequential :any]] [:vector :symbol]])

(malli.core/=> arity-findings [:=> [:cat [:sequential :any]] :map])

(malli.core/=> classify [:=> [:cat :any] [:maybe :map]])

(malli.core/=> suggest [:=> [:cat [:maybe :map]] [:maybe :map]])

(malli.core/=> scan-file [:=> [:cat :map] :any])
