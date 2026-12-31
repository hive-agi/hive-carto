;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.detectors.cross-ns-bare-keys
  "Cross-namespace bare-key detector: the confirmation tier of the
   `namespaced-keys` recipe.

   The recipe flags every public var that publishes a map with two or more
   unqualified keyword keys, file by file. This detector keeps only the ones
   whose bare keys are READ in another namespace, which is what makes a bare
   key a cross-namespace contract.

   Algorithm
   ---------
   1. Enumerate the source files of `:scope` (carto-search rows grouped by
      :file); test files are skipped unless `:include-tests?`.
   2. Read each file ONCE. Producers: `namespaced-keys-scan/scan-source` hits.
      Reads: per namespace, the bare keywords it consumes through
        - keyword invocation `(:k m)` / `(:k m default)`,
        - `(get m :k)`, `(get-in m [:k ...])` (first path step),
        - `{:keys [k ...]}` destructuring.
   3. A producer row survives when at least one of its bare keys is read in a
      namespace other than its own.

   Emit: {:qn :file :line :reason :confidence :bare-keys :cross-ns-keys
          :consumer-nses :suggested-keys}
   `:cross-ns-keys` maps each confirmed key to the sorted reading namespaces.

   Confidence: 0.5 + 0.1 per distinct reading namespace, capped at 0.9.
   REVIEW-ONLY: it reports, it never rewrites.

   Missing carto data or unreadable files yield [] rather than throwing."
  (:require [clojure.string :as str]
            [hive-carto.carto-editing.queries :as cq]
            [hive-carto.cartography.detectors.core :as core]
            [hive-carto.cartography.recipes.namespaced-keys-scan :as nk]
            [hive-dsl.result :refer [rescue]]
            [hive-shape.parse.forms :as forms]
            [malli.core :as m]))

(def ^:private search-limit 5000)

(def ^:private ns-clause-keys
  "Keyword heads of ns clauses, never a key read."
  #{:require :import :use :refer-clojure :gen-class :load :require-macros})

;; =============================================================================
;; Pure: key reads
;; =============================================================================

(defn- bare-kw [x] (when (nk/bare-keyword? x) x))

(defn- reads-in-node
  "Bare keywords one sexpr node reads directly (not its children)."
  [x]
  (cond
    (and (seq? x) (keyword? (first x)) (<= 2 (count x) 3)
         (not (ns-clause-keys (first x))))
    (keep bare-kw [(first x)])

    (and (seq? x) (= 'get (first x)) (<= 3 (count x)))
    (keep bare-kw [(nth x 2)])

    (and (seq? x) (= 'get-in (first x)) (<= 3 (count x)) (vector? (nth x 2)))
    (keep bare-kw [(first (nth x 2))])

    (and (map? x) (vector? (:keys x)))
    (keep (fn [s] (when (and (or (symbol? s) (keyword? s)) (nil? (namespace s)))
                    (keyword (name s))))
          (:keys x))

    :else nil))

(defn key-reads
  "The set of bare keywords sexpr `form` reads anywhere in its tree."
  [form]
  (into #{} (mapcat reads-in-node) (tree-seq coll? seq form)))

(defn ns-requires
  "Pure: the set of namespace names (strings) an `(ns ...)` sexpr requires via
   `:require`/`:use` libspecs (`[a.b :as x]` or bare `a.b`). Prefix lists are
   skipped. #{} for anything else."
  [ns-sexpr]
  (if-not (and (seq? ns-sexpr) (= 'ns (first ns-sexpr)))
    #{}
    (into #{}
          (comp (filter #(and (seq? %) (#{:require :use} (first %))))
                (mapcat rest)
                (keep #(cond (symbol? %) (str %)
                             (and (vector? %) (symbol? (first %))
                                  (not (some vector? (rest %))))
                             (str (first %)))))
          ns-sexpr)))

(defn file-facts
  "Pure: one file's source -> {:ns :file :requires #{ns} :producers [hit ...]
   :reads #{kw}}. nil when the source declares no namespace or will not parse."
  [{:keys [file source]}]
  (rescue nil
    (let [{ns-name :ns outline :forms} (forms/file-outline source)]
      (when ns-name
        {:ns        (str ns-name)
         :file      file
         :requires  (ns-requires (nk/read-form source))
         :producers (nk/scan-source source :file file)
         :reads     (into #{}
                          (comp (remove #(= :ns (:type %)))
                                (keep :body-str)
                                (keep nk/read-form)
                                (mapcat key-reads))
                          outline)}))))

;; =============================================================================
;; Pure: confirmation
;; =============================================================================

(defn confidence-of
  "0.5 + 0.1 per distinct reading namespace, capped at 0.9."
  [n-consumer-nses]
  (min 0.9 (/ (+ 5 n-consumer-nses) 10.0)))

(defn- confirm-hit
  "A detector row for producer `hit` of namespace `own-ns`, or nil when no
   other namespace reads any of its bare keys. `readers` is {kw #{ns}}."
  [own-ns readers hit]
  (let [details (get-in hit [:classification :details])
        cross   (into (sorted-map)
                      (keep (fn [k]
                              (when-let [nses (seq (disj (get readers k #{}) own-ns))]
                                [k (vec (sort nses))])))
                      (:bare-keys details))]
    (when (seq cross)
      (let [consumers (vec (sort (distinct (mapcat val cross))))]
        {:qn             (str own-ns "/" (:enclosing-fn hit))
         :file           (:file hit)
         :line           (:line hit)
         :confidence     (confidence-of (count consumers))
         :reason         (str "bare keys " (str/join " " (keys cross))
                              " published here are read in "
                              (str/join ", " consumers)
                              "; qualify them (namespaced-keys recipe).")
         :bare-keys      (:bare-keys details)
         :cross-ns-keys  cross
         :consumer-nses  consumers
         :suggested-keys (:suggested-keys details)}))))

(defn facts->rows
  "Pure: per-file facts -> confirmed rows, ranked by confidence desc then qn."
  [facts]
  (let [facts   (filterv some? facts)
        readers (reduce (fn [acc {:keys [ns reads]}]
                          (reduce #(update %1 %2 (fnil conj #{}) ns) acc reads))
                        {} facts)]
    (->> facts
         (mapcat (fn [{:keys [ns producers]}]
                   (keep #(confirm-hit ns readers %) producers)))
         (sort-by (juxt (comp - :confidence) :qn))
         vec)))

;; =============================================================================
;; Source seam + run-fn
;; =============================================================================

(defn- scope-files
  "Distinct source files carto indexes for `scope`."
  [scope]
  (rescue []
    (->> (cq/carto-search {:ns-pattern "" :code-only? true :scope scope :limit search-limit})
         (keep :file)
         distinct
         vec)))

(defn- disk-source [file] (rescue nil (slurp file)))

(defn run-fn
  "Detector entry-point. Params: :scope (required), :include-tests?.
   The 2-arity takes `{:list-files (fn [scope] files) :read-source (fn [file] str)}`."
  ([params] (run-fn params {:list-files scope-files :read-source disk-source}))
  ([{:keys [scope include-tests?]} {:keys [list-files read-source]}]
   (let [scope' (when (string? scope) (not-empty (str/trim scope)))]
     (if-not scope'
       []
       (->> (list-files scope')
            (remove #(and (not include-tests?) (core/test-source? %)))
            (keep (fn [f] (when-let [src (read-source f)]
                            (file-facts {:file f :source src}))))
            facts->rows)))))

;; =============================================================================
;; Contracts
;; =============================================================================

(m/=> key-reads [:=> [:cat :any] [:set :keyword]])

(m/=> confidence-of [:=> [:cat :int] number?])

(m/=> facts->rows [:=> [:cat [:sequential :any]] [:vector :map]])

;; =============================================================================
;; Registration
;; =============================================================================

(core/register!
 :cross-ns-bare-keys
 {:name        "cross-ns-bare-keys"
  :description (str "Confirm namespaced-keys recipe hits across namespaces: "
                    "public maps keyed by bare keywords that ANOTHER ns reads "
                    "via (:k m), get/get-in or {:keys [..]}. Review-only.")
  :run-fn      #'run-fn
  :footprint   {:ns-pattern-honored? false
                :form-types          #{"def" "defonce" "defn"}
                :relations           #{}
                :params-keys         #{:scope :include-tests?}}})
