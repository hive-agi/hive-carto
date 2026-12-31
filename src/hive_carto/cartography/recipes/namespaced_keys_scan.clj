;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.recipes.namespaced-keys-scan
  "Scanner for the `namespaced-keys` recipe: find PUBLIC vars whose value, or
   whose returned form, is a map literal keyed by two or more UNQUALIFIED
   keywords (`:id`, `:name`, `:created-at`).

   A bare key collides silently with every other bare key of the same name in
   the codebase; a qualified key (`:order/id`) names its owner. A public var is
   where such a map stops being local data and becomes a contract.

   ## Kind (REVIEW-ONLY, no `:new-body`)

     :bare-key-map-public  0.6
       A public `def`/`defonce` whose value, or a public `defn` whose returned
       form (in any arity, through let/do/when/if/cond/case/try tails), is a map
       literal carrying `min-bare-keys` or more unqualified keyword keys.

   ## Exclusions (each is pinned by the test)

     - `[:map ...]` malli schemas: a vector, never a map literal.
     - `defrecord`/`deftype`: not a def/defn, so never scanned.
     - private vars (`defn-`, `^:private`): not a contract.
     - maps whose keyword keys are all qualified (`:a/b`, `::k`, `#:ns{}`).
     - `{:keys [...]}` / `:strs` / `:syms` destructuring shapes.
     - maps with fewer than `min-bare-keys` bare keys.
     - a map literal passed as an ARGUMENT (`(db/insert! :orders {...})`): only
       returned map literals count, a payload is data, not a contract.

   ## Why no `:new-body`

   Qualifying a key renames it at every consumer, and `scan-file` sees one
   file. The cross-namespace confirmation (built here, read there) needs the KG
   and belongs to a detector, not to this recipe.

   `scan-source` is pure; `scan-file` is the IO wrapper
   `recipes.core/run-recipe` dispatches to."
  (:require [clojure.string :as str]
            [hive-dsl.result :as r]
            [hive-shape.parse.forms :as forms]
            [malli.core]
            [rewrite-clj.zip :as z]))

;; =============================================================================
;; Constants
;; =============================================================================

(def bare-key-confidence
  "Confidence of every namespaced-keys hit. Review band, well under the apply
   pipeline's 0.85 auto-approve threshold, and the suggestion carries no body."
  0.6)

(def min-bare-keys
  "Smallest count of unqualified keyword keys that makes a map a bare-key
   contract. One bare key is a tag, not a record shape."
  2)

(def ^:private value-form-types
  "Outline form types whose VALUE is the last form."
  #{:def :defonce})

(def ^:private fn-form-types
  "Outline form types whose RETURNED forms are inspected."
  #{:defn})

(def ^:private tail-heads
  "Heads whose returned form is their last form."
  #{"let" "let*" "loop" "loop*" "binding" "with-open" "when-let" "when-some"
    "when-first" "locking" "do" "when" "when-not"})

(def ^:private branch-heads
  "Heads whose returned forms are every branch after the test."
  #{"if" "if-not" "if-let" "if-some"})

(def ^:private destructure-keys
  "Keys that mark a map as a destructuring form rather than data."
  #{:keys :strs :syms})

;; =============================================================================
;; Pure: reading
;; =============================================================================

(defn read-form
  "The sexpr of the first top-level form in `form-text`, or nil when it does
   not parse. Uses rewrite-clj so `::kw` and reader conditionals read without a
   namespace context (`::kw` reads as a qualified keyword)."
  [form-text]
  (r/rescue nil (z/sexpr (z/of-string (str form-text)))))

(defn- head-name
  "The NAME of the head symbol of `x` when it is a list with a symbol head."
  [x]
  (when (and (seq? x) (symbol? (first x))) (name (first x))))

(defn bare-keyword?
  "True when `k` is a keyword with no namespace."
  [k]
  (and (keyword? k) (nil? (namespace k))))

(defn destructuring-map?
  "True when `m` has the shape of a `{:keys [...]}` destructuring form."
  [m]
  (boolean (some (fn [[k v]] (and (contains? destructure-keys k) (vector? v))) m)))

(defn bare-keys
  "The unqualified keyword keys of map literal `m`, sorted by name; [] for a
   destructuring map or a non-map."
  [m]
  (if (and (map? m) (not (destructuring-map? m)))
    (vec (sort-by name (filter bare-keyword? (keys m))))
    []))

;; =============================================================================
;; Pure: returned forms
;; =============================================================================

(defn- case-results
  "The result forms of a `case` clause list (after the dispatch expr)."
  [clauses]
  (concat (take-nth 2 (rest clauses))
          (when (odd? (count clauses)) [(last clauses)])))

(defn- try-results
  "The result forms of a `try`: the last body form and each catch's last form."
  [x]
  (let [clause? #(contains? #{"catch" "finally"} (head-name %))
        [body handlers] (split-with (complement clause?) (rest x))]
    (concat (when (seq body) [(last body)])
            (keep #(when (and (= "catch" (head-name %)) (< 3 (count %))) (last %))
                  handlers))))

(defn returned-forms
  "The forms `x` evaluates to in tail position, following let/do/when tails,
   if/cond/case branches and try/catch results. A map literal returns itself;
   any other call is opaque and returns []: a map passed as an ARGUMENT is never
   a returned form."
  [x]
  (let [h (head-name x)]
    (cond
      (map? x)          [x]
      (nil? h)          []
      (tail-heads h)    (if (< 2 (count x)) (returned-forms (last x)) [])
      (branch-heads h)  (vec (mapcat returned-forms (drop 2 x)))
      (= "cond" h)      (vec (mapcat returned-forms (take-nth 2 (drop 2 x))))
      (= "case" h)      (vec (mapcat returned-forms (case-results (drop 2 x))))
      (= "try" h)       (vec (mapcat returned-forms (try-results x)))
      :else             [])))

(defn arity-bodies
  "The bodies of a `defn` sexpr, one vector of forms per arity. Skips the name,
   an optional docstring and an optional attr-map."
  [defn-sexpr]
  (let [tail (drop-while #(or (string? %) (map? %)) (drop 2 defn-sexpr))]
    (if (vector? (first tail))
      [(vec (rest tail))]
      (into [] (keep (fn [a] (when (and (seq? a) (vector? (first a))) (vec (rest a)))))
            tail))))

(defn contract-maps
  "The map literals a top-level form publishes: a def's value, or every
   returned map of every defn arity. `type` is the outline form type."
  [type sexpr]
  (cond
    (and (value-form-types type) (seq? sexpr) (< 2 (count sexpr)))
    (returned-forms (last sexpr))

    (fn-form-types type)
    (vec (mapcat (fn [body] (when (seq body) (returned-forms (last body))))
                 (arity-bodies sexpr)))

    :else []))

;; =============================================================================
;; Pure: classification
;; =============================================================================

(defn ns-qualifier
  "The suggested key qualifier for namespace `ns-name`: its last segment
   (`acme.orders` -> \"orders\"), or nil."
  [ns-name]
  (let [s (str ns-name)]
    (when-not (str/blank? s)
      (subs s (inc (or (str/last-index-of s ".") -1))))))

(defn classify
  "Classify the contract maps of one public var. Returns {:kind :confidence
   :details} when any map carries `min-bare-keys` or more bare keys, else nil."
  [maps qualifier]
  (let [offending (filterv #(<= min-bare-keys (count (bare-keys %))) maps)]
    (when (seq offending)
      (let [ks (vec (distinct (mapcat bare-keys offending)))]
        {:kind       :bare-key-map-public
         :confidence bare-key-confidence
         :details    {:bare-keys      ks
                      :map-count      (count offending)
                      :qualifier      qualifier
                      :suggested-keys (when qualifier
                                        (mapv #(keyword qualifier (name %)) ks))}}))))

(defn suggest
  "Review-only suggestion. `:new-body` is ALWAYS nil: qualifying a key renames
   it at every consumer, outside the scanned file."
  [{:keys [kind confidence details]}]
  (when kind
    {:new-body   nil
     :confidence confidence
     :kind       kind
     :reason
     (str "namespaced-keys: public map keyed by bare "
          (str/join " " (:bare-keys details))
          (when-let [sk (seq (:suggested-keys details))]
            (str "; qualify as " (str/join " " sk)))
          ". REVIEW: every consumer of these keys is renamed with them.")}))

;; =============================================================================
;; Pure: scan
;; =============================================================================

(defn- hit-for
  "One hit for an outline row, or nil when it publishes no bare-key map."
  [file qualifier {:keys [type line col body-str private?] :as row}]
  (when (and (not private?) body-str
             (or (value-form-types type) (fn-form-types type)))
    (when-let [cls (some-> (read-form body-str)
                           (->> (contract-maps type))
                           (classify qualifier))]
      {:file           file
       :line           line
       :col            (or col 1)
       :old-body-str   body-str
       :enclosing-fn   (:name row)
       :classification cls
       :suggestion     (suggest cls)})))

(defn scan-source
  "Pure: walk the public vars of `source-str` and return a vec of review-only
   namespaced-keys candidates. `:file` threads a path onto each hit. Returns []
   for unparseable or blank source."
  [source-str & {:keys [file]}]
  (or (r/rescue
       []
       (let [{ns-name :ns outline :forms} (forms/file-outline source-str)
             qualifier (ns-qualifier ns-name)]
         (->> outline
              (keep #(hit-for file qualifier %))
              vec)))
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
    {:error "namespaced-keys scan-file: missing :file param"}
    (if-let [src (r/rescue nil (slurp file))]
      (scan-source src :file file)
      {:error (str "Unreadable file: " file)})))

;; =============================================================================
;; Contracts
;; =============================================================================

(malli.core/=> bare-keyword? [:=> [:cat :any] :boolean])

(malli.core/=> destructuring-map? [:=> [:cat :map] :boolean])

(malli.core/=> bare-keys [:=> [:cat :any] [:vector :keyword]])

(malli.core/=> returned-forms [:=> [:cat :any] [:sequential :any]])

(malli.core/=> arity-bodies [:=> [:cat [:sequential :any]] [:vector [:vector :any]]])

(malli.core/=> contract-maps [:=> [:cat :keyword :any] [:sequential :any]])

(malli.core/=> ns-qualifier [:=> [:cat :any] [:maybe :string]])

(malli.core/=> classify [:=> [:cat [:sequential :any] [:maybe :string]] [:maybe :map]])

(malli.core/=> suggest [:=> [:cat [:maybe :map]] [:maybe :map]])

(malli.core/=> scan-file [:=> [:cat :map] :any])
