;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.detectors.cond-type-dispatch
  "Type-dispatch ladder detector: a `defn` that switches on the TYPE of a
   subject instead of a value key. Three shapes:

     (cond (instance? A x) ... (instance? B x) ...)   :cond-instance
     (condp instance? x A ... B ...)                  :condp-instance
     (case (type x) ...) / (case (class x) ...)       :case-type

   Each is a closed dispatch a new type forces an edit to (the OCP
   violation a defmulti on `class`/`type` removes). Sibling of :case-ladder,
   which only sees `(case (KW x))` keyword ladders, and of :dyn-dispatch,
   which flags EXISTING multimethods missing a :default.

   Rows are detector-canonical (`:qn :file :line :reason :confidence`) plus
   {:pattern :subject :dispatch-fn :types :has-default? :branch-count}.
   Confidence: 0.8 for >= 3 type branches, else 0.6. A cond ladder needs at
   least two instance? tests on the same subject. An empty scope yields []."
  (:require [clojure.string :as str]
            [hive-carto.carto-editing.queries :as cq]
            [hive-carto.cartography.detectors.core :as core]
            [rewrite-clj.node :as n]
            [rewrite-clj.parser :as p]
            [hive-dsl.result :refer [rescue]]))

(def ^:private search-limit 5000)

;; =============================================================================
;; Pure ladder recognition over s-expressions
;; =============================================================================

(defn- head? [form sym]
  (and (seq? form) (= sym (first form))))

(defn- instance-test
  "`(instance? T x)` -> {:type T :subject x}, else nil."
  [test]
  (when (and (head? test 'instance?) (= 3 (count test))
             (symbol? (nth test 1)) (symbol? (nth test 2)))
    {:type (nth test 1) :subject (nth test 2)}))

(defn- default-test? [test]
  (or (= :else test) (true? test)))

(defn- cond-instance
  "A `(cond ...)` form whose type tests share one subject -> ladder | nil."
  [form]
  (when (head? form 'cond)
    (let [pairs (partition 2 (rest form))
          tests (map first pairs)
          inst (keep instance-test tests)
          subjects (set (map :subject inst))]
      (when (and (>= (count inst) 2) (= 1 (count subjects)))
        {:pattern :cond-instance
         :subject (first subjects)
         :dispatch-fn 'class
         :types (mapv :type inst)
         :has-default? (boolean (some default-test? tests))
         :branch-count (count pairs)}))))

(defn- condp-instance
  "`(condp instance? x T a U b [default])` -> ladder | nil."
  [form]
  (when (and (head? form 'condp) (= 'instance? (second form))
             (symbol? (nth form 2 nil)))
    (let [clauses (drop 3 form)
          pairs (partition 2 clauses)
          types (into [] (comp (map first) (filter symbol?)) pairs)]
      (when (>= (count types) 2)
        {:pattern :condp-instance
         :subject (nth form 2)
         :dispatch-fn 'class
         :types types
         :has-default? (odd? (count clauses))
         :branch-count (count pairs)}))))

(defn- case-type
  "`(case (type x) ...)` / `(case (class x) ...)` -> ladder | nil."
  [form]
  (when (head? form 'case)
    (let [disp (second form)]
      (when (and (seq? disp) (= 2 (count disp))
                 (#{'type 'class} (first disp)) (symbol? (second disp)))
        (let [clauses (drop 2 form)
              pairs (partition 2 clauses)]
          {:pattern :case-type
           :subject (second disp)
           :dispatch-fn (first disp)
           :types (mapv first pairs)
           :has-default? (odd? (count clauses))
           :branch-count (count pairs)})))))

(defn form->ladder
  "Pure: a form (s-expression) -> the first type-dispatch ladder anywhere in
   it (let-binding vectors and other collections included), or nil."
  [form]
  (some (some-fn cond-instance condp-instance case-type)
        (filter seq? (tree-seq coll? seq form))))

(defn parse-cond-type
  "Pure: `defn` source string -> nil | ladder map
   {:pattern :subject :dispatch-fn :types :has-default? :branch-count}.
   nil on any parse fault."
  [source]
  (rescue nil
    (form->ladder (n/sexpr (p/parse-string source)))))

;; =============================================================================
;; Row assembly (pure)
;; =============================================================================

(defn- score [ladder]
  (if (>= (count (:types ladder)) 3) 0.8 0.6))

(defn- reason [qn ladder]
  (format "defn '%s' dispatches on the type of `%s` via a %d-branch %s ladder: a closed type dispatch a new type forces an edit to. Refactor to a defmulti on `%s`."
          qn (:subject ladder) (:branch-count ladder)
          (name (:pattern ladder)) (:dispatch-fn ladder)))

(defn ladder->row
  "Pure: detector row for `qn`/`file`/`line` and a recognised `ladder`."
  [{:keys [qn file line]} ladder]
  (merge {:kind :cond-type-dispatch
          :qn qn :file file :line line
          :reason (reason qn ladder)
          :confidence (score ladder)}
         ladder))

(defn- qn-name [qn]
  (let [s (str qn) i (str/last-index-of s "/")]
    (if i (subs s (inc i)) s)))

(defn- top-forms
  "Pure: file source -> [{:line :name :form}] for each top-level list, parsed
   once. A form whose sexpr cannot be built (reader features) is skipped."
  [source]
  (rescue []
    (into []
          (keep (fn [node]
                  (when (= :list (n/tag node))
                    (when-let [form (rescue nil (n/sexpr node))]
                      {:line (:row (meta node))
                       :name (let [nm (second form)] (when (symbol? nm) (name nm)))
                       :form form}))))
          (n/children (p/parse-string-all source)))))

(defn file-source->rows
  "Pure: ONE file's source + its index `entries` -> detector rows. Entries
   are matched to top-level forms by line, else by defined name. A source
   with no `instance?`, `type` or `class` token is ruled out unparsed."
  [{:keys [file source entries]}]
  (if-not (and (string? source)
               (some #(str/includes? source %) ["instance?" "(type " "(class "]))
    []
    (let [forms (top-forms source)
          by-line (into {} (map (juxt :line identity)) forms)
          by-name (group-by :name forms)]
      (into []
            (keep (fn [{:keys [qn line]}]
                    (when-let [f (or (get by-line line)
                                     (first (get by-name (qn-name qn))))]
                      (when-let [ladder (form->ladder (:form f))]
                        (ladder->row {:qn qn :file file
                                      :line (or line (:line f))}
                                     ladder)))))
            entries))))

(defn entries->rows
  "Group index `entries` by :file and read each file once through
   `read-source` (file -> string | nil). Entries without :file are dropped.
   Pure when `read-source` is."
  [read-source entries]
  (let [entries' (vals (into {} (map (juxt :qn identity)) entries))]
    (into []
          (mapcat (fn [[file es]]
                    (file-source->rows {:file file
                                        :source (read-source file)
                                        :entries es})))
          (sort-by key (group-by :file (filter :file entries'))))))

;; =============================================================================
;; Carto bridges (guard missing data)
;; =============================================================================

(defn- search-form-type [form-type scope]
  (rescue []
    (cq/carto-search {:form-type form-type :scope scope :limit search-limit})))

(defn- disk-source [file]
  (rescue nil (slurp file)))

(defn run-fn
  "Detector entry-point: enumerate `defn`/`defn-` in :scope, read each file
   once, emit a row per type-dispatch ladder."
  [{:keys [scope]}]
  (let [scope' (when (string? scope) (not-empty (str/trim scope)))]
    (if-not scope'
      []
      (entries->rows disk-source
                     (concat (search-form-type "defn" scope')
                             (search-form-type "defn-" scope'))))))

;; =============================================================================
;; Registration
;; =============================================================================

(core/register!
 :cond-type-dispatch
 {:name        "cond-type-dispatch"
  :description (str "Flag `defn` forms that dispatch on a subject's type: "
                    "cond/instance? chains, condp instance?, and "
                    "case on (type x) / (class x). A closed type dispatch "
                    "that a defmulti on class/type opens.")
  :run-fn      #'run-fn
  :footprint   {:ns-pattern-honored? false
                :form-types          #{"defn" "defn-"}
                :relations           #{}
                :params-keys         #{:scope}}})
