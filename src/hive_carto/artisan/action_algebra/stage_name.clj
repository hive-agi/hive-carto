;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.stage-name
  "Stage names derived from the forms an extract-stage cut lifts, and the
   choice of a name no local, core var or sibling already holds."
  (:require [clojure.string :as str]
            [malli.core :as m]))

(def ^:private binding-heads
  "Heads whose first binding vector names what the form computes."
  '#{let when-let if-let when-some if-some loop binding with-open})

(def ^:private branch-heads
  "Heads that choose between branches."
  '#{if if-not when when-not when-first cond condp case})

(def ^:private control-heads
  "Heads that say how a form evaluates, not what it does."
  (into binding-heads
        (concat branch-heads
                '[letfn do doseq for try and or -> ->> some-> some->> cond-> cond->>
                  fn fn* comment])))

(def ^:private max-segments
  "Most hyphen segments a derived subject keeps."
  4)

(def ^:private valid-name
  "An unqualified function name."
  #"[A-Za-z_][A-Za-z0-9_?!*+<>=.'-]*")

(defn- head
  "Unqualified head symbol of `form` when it is a list headed by a symbol."
  [form]
  (when (and (seq? form) (symbol? (first form)))
    (symbol (name (first form)))))

(defn- slug
  "`x`'s name as lowercase hyphen segments without `!`/`?`, at most
   `max-segments`; nil when nothing is left."
  [x]
  (let [segs (->> (str/split (str/lower-case (name x)) #"[^a-z0-9]+")
                  (remove str/blank?)
                  (take max-segments))]
    (when (seq segs) (str/join "-" segs))))

(defn- first-keyword
  "The first keyword met in a depth-first walk of `form`, or nil."
  [form]
  (first (filter keyword? (tree-seq coll? seq form))))

(defn- first-binding
  "The first symbol bound by `form` when its head is in `binding-heads`."
  [form]
  (when (contains? binding-heads (head form))
    (let [bv (second form)]
      (when (and (vector? bv) (symbol? (first bv)))
        (first bv)))))

(defn- inner-head
  "Head of the first list below `form`, depth-first, outside `control-heads`."
  [form]
  (->> (rest (tree-seq seq? seq form))
       (map head)
       (remove (fn [h] (or (nil? h) (contains? control-heads h))))
       first))

(defn- base-name
  "Name stem for one lifted `form`, or nil: its first binding for a binding
   form; `<subject>-branch` for a branch form; else `<head>-<subject>`, where
   the subject is the first keyword, else the first inner call head."
  [form]
  (let [h (head form)
        subject (or (some-> (first-keyword form) slug)
                    (some-> (inner-head form) slug))]
    (cond
      (nil? h) nil
      (first-binding form) (slug (first-binding form))
      (contains? branch-heads h) (some-> subject (str "-branch"))
      (contains? control-heads h) subject
      :else (let [v (slug h)]
              (cond (and v subject (not= v subject)) (str v "-" subject)
                    :else (or v subject))))))

(defn derive-name
  "Stage name for the lifted `forms` (data, in source order), named after the
   first form (see `base-name`). More than one form appends `-and-<n>-more`;
   a first-form head ending in `!` puts `!` last. nil when nothing names it."
  [forms]
  (let [form (first forms)
        bang? (some-> (head form) name (str/ends-with? "!"))]
    (when-let [stem (base-name form)]
      (str stem
           (when (next forms) (str "-and-" (dec (count forms)) "-more"))
           (when bang? "!")))))

(defn taken?
  "True when `nm` cannot name a new private fn: not a valid unqualified name,
   a special form, a clojure.core var, or a member of the string set `taken`."
  [taken nm]
  (let [sym (symbol nm)]
    (or (not (re-matches valid-name nm))
        (special-symbol? sym)
        (contains? (ns-publics 'clojure.core) sym)
        (contains? taken nm))))

(def ^:private max-fallbacks
  "Numbered fallback names `pick-name` tries before it gives up."
  16)

(defn fallback-name
  "`<caller>-stage` for the caller name `caller`, its chars outside a valid
   name dropped and prefixed `stage-` when it then does not start with a
   letter or `_`: `-main` gives `stage-main-stage`."
  [caller]
  (let [clean (str/replace (str caller) #"[^A-Za-z0-9_?!*+<>=.'-]" "")
        clean (if (re-matches #"[A-Za-z_].*" clean) clean (str "stage" (when-not (str/starts-with? clean "-") "-") clean))]
    (str clean "-stage")))

(defn pick-name
  "The first of `derived`, `derived-stage`, `fallback`, `fallback-2` ..
   `fallback-<max-fallbacks>` that `taken?` lets through for the string set
   `taken`, or nil when every one is taken."
  [derived fallback taken]
  (let [tries (concat (when derived [derived (str derived "-stage")])
                      [fallback]
                      (map #(str fallback "-" %) (range 2 (inc max-fallbacks))))]
    (first (remove #(taken? taken %) tries))))

(m/=> derive-name [:=> [:cat [:sequential :any]] [:maybe :string]])
(m/=> taken? [:=> [:cat [:set :string] :string] :boolean])
(m/=> fallback-name [:=> [:cat [:string {:gen/elements ["f" "-main" "->thing" "*x*" "9z"]}]] :string])
(m/=> pick-name [:=> [:cat [:maybe :string] :string [:set :string]] [:maybe :string]])
