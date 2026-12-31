;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.candidate.mallify.static.facts
  "Projection of read Clojure forms into the code-fact vocabulary the static
   inference rules consume.

   Parameter structure comes from `clojure.core.specs.alpha` — spec conforms
   Clojure SYNTAX (nested destructuring, & rest, :or, :as) and malli expresses
   the CONTRACT, so neither duplicates the other. Reader metadata is read off
   the raw parameter, because conforming discards it.

   Evidence sources, and deliberately no others: parameter type hints,
   destructuring shape, call sites into functions defined alongside, and the
   value positions of a body.

   Emitted predicates:

     [:fn/def             qn arity]
     [:fn/param           qn idx sym]
     [:fn/hint            qn idx class-sym]
     [:fn/destructure     qn idx :map|:seq]
     [:fn/contract        qn schema]
     [:fn/multi-arity     qn]
     [:code/call          qn callee-qn arg-idx param-sym]
     [:fn/return-tails    qn n]
     [:fn/returns-literal qn idx schema]
     [:fn/returns-call    qn idx callee-qn]

   Callee resolution is same-namespace only: an unqualified call naming a
   function defined among `forms` resolves, anything else is ignored. A
   multi-arity `defn` emits `:fn/multi-arity` and no parameter facts, because
   one function schema cannot describe two arg vectors."
  (:require [clojure.core.specs.alpha :as cs]
            [clojure.spec.alpha :as s]
            [clojure.string :as str]
            [malli.core :as m]
            [hive-carto.candidate.mallify.static.resolve :as res]))

(def ^:private boolean-ops
  "Operators whose value is always a boolean."
  #{"=" "not=" "not" "boolean" "contains?" "instance?" "identical?" "even?"
    "odd?" "empty?" "some?" "nil?" "true?" "false?"})

(defn- qualify
  [ns-sym sym]
  (symbol (str ns-sym) (str sym)))

(defn- defn-form?
  [form]
  (and (seq? form) (contains? #{'defn 'defn-} (first form)) (symbol? (second form))))

(defn- schema-form?
  "True for an `(m/=> name schema)` form under any alias."
  [form]
  (and (seq? form) (symbol? (first form)) (= "=>" (name (first form)))
       (= 3 (count form))))

(defn- fn-arities
  "`[[params body-forms] ...]` for a `defn` form."
  [form]
  (let [tail (drop 2 form)
        tail (cond-> tail (string? (first tail)) rest)
        tail (cond-> tail (map? (first tail)) rest)]
    (if (vector? (first tail))
      [[(first tail) (rest tail)]]
      (keep (fn [a]
              (when (and (seq? a) (vector? (first a)))
                [(first a) (rest a)]))
            tail))))

(defn param-kind
  "`[:local-symbol sym]`, `[:map-destructure _]`, `[:seq-destructure _]` or nil,
   as `clojure.core.specs.alpha/binding-form` conforms `p`."
  [p]
  (let [c (s/conform ::cs/binding-form p)]
    (when-not (s/invalid? c) c)))

(defn- param-facts
  "Facts describing one parameter of `qn` at `idx`."
  [qn idx p]
  (let [[kind payload] (param-kind p)
        tag            (:tag (meta p))]
    (cond-> []
      (= :local-symbol kind)    (conj [:fn/param qn idx payload])
      tag                       (conj [:fn/hint qn idx tag])
      (= :map-destructure kind) (conj [:fn/destructure qn idx :map])
      (= :seq-destructure kind) (conj [:fn/destructure qn idx :seq]))))

(defn- tail-forms
  "Value-position expressions of `form`.

   A branching form that can fall through WITHOUT running any branch has `nil`
   among its value positions. Omitting it makes the derived return type too
   NARROW, which is the one thing sound inference must never be: `when` and its
   family yield nil on a falsy test, an `if` with no else yields nil, and a
   `cond` whose tests all fail yields nil unless it carries an `:else`."
  [form]
  (if-not (seq? form)
    [form]
    (let [nm (let [op (first form)] (when (symbol? op) (name op)))]
      (case nm
        ("if" "if-not" "if-let" "if-some")
        (cond-> (vec (mapcat tail-forms (drop 2 form)))
          (= 3 (count form)) (conj nil))

        ("and" "or")
        (mapcat tail-forms (rest form))

        ("do" "let" "let*" "loop" "binding")
        (tail-forms (last form))

        ("when" "when-not" "when-let" "when-some" "when-first")
        (conj (vec (tail-forms (last form))) nil)

        ("cond")
        (cond-> (vec (mapcat tail-forms (take-nth 2 (drop 2 form))))
          (not-any? #{:else true} (take-nth 2 (rest form))) (conj nil))

        [form]))))

(defn- literal-schema
  "Malli schema for `form` when its value shape is known from the form alone.

   The collection shapes carry `:any` children rather than standing bare:
   malli's `:vector` and `:set` are collection schemas and REJECT a bare
   keyword with `:malli.core/child-error`, so a bare one would assemble into a
   contract that throws when the file carrying it is loaded. `:map` is a valid
   bare schema and stays as it is."
  [form]
  (cond
    (keyword? form) [:enum form]
    (boolean? form) :boolean
    (string? form)  :string
    (integer? form) :int
    (double? form)  :double
    (nil? form)     :nil
    (map? form)     :map
    (vector? form)  [:vector :any]
    (set? form)     [:set :any]
    (seq? form)     (let [op (first form)]
                      (when (symbol? op)
                        (let [n (name op)]
                          (when (or (contains? boolean-ops n)
                                    (and (> (count n) 1) (str/ends-with? n "?")))
                            :boolean))))
    :else nil))

(def ^:private pred->schema
  "Core predicate name -> the malli schema asserting it states.

   Every entry is a schema malli accepts BARE; a collection predicate like
   `vector?` is deliberately absent, because `:vector` is a collection schema
   that rejects a bare keyword and `[:vector :any]` would claim more about the
   elements than `vector?` checked."
  '{string?            :string
    int?               :int
    integer?           :int
    double?            :double
    float?             :float
    boolean?           :boolean
    keyword?           :keyword
    qualified-keyword? :qualified-keyword
    symbol?            :symbol
    qualified-symbol?  :qualified-symbol
    uuid?              :uuid
    map?               :map
    nil?               :nil
    some?              :some})

(defn- core-pred-schema
  "Schema asserted by predicate symbol `sym`, or nil.

   Only an unqualified name or an explicitly `clojure.core`-qualified one is
   read, so `other.ns/string?` never binds to the core table. An unqualified
   name shadowed by a local `defn` of the same name would still bind here;
   that is the same trade the reader makes and the table holds core names a
   namespace is unlikely to redefine."
  [sym]
  (when (and (symbol? sym)
             (let [ns' (namespace sym)] (or (nil? ns') (= "clojure.core" ns'))))
    (get pred->schema (symbol (name sym)))))

(defn- pre-post-map
  "The `{:pre [...] :post [...]}` map of `body`, or nil.

   A map is only read as one when it declares `:pre`/`:post` AND something
   follows it: `(defn f [] {:a 1})` has a map as its whole body, and that map
   is the RETURN VALUE, not a condition map."
  [body]
  (let [m (first body)]
    (when (and (map? m) (next body) (or (contains? m :pre) (contains? m :post)))
      m)))

(defn- precondition-facts
  "Facts asserted by `body`'s `:pre` conditions about `params`.

   A `:pre` entry is a REQUIREMENT: whenever the body runs, it held. So
   `(string? s)` states what `s` is, soundly and about an ARGUMENT — the
   position parameter inference otherwise has almost no sound evidence for.

   `(instance? C x)` emits `:fn/hint`, not a new predicate: it is the same
   evidence a `^C x` hint carries, and one vocabulary for it means one rule.
   Anything else in the `:pre` vector contributes nothing."
  [qn params body]
  (let [idx-of (into {}
                     (keep-indexed (fn [i p]
                                     (let [[k v] (param-kind p)]
                                       (when (= :local-symbol k) [v i]))))
                     params)]
    (for [form  (:pre (pre-post-map body))
          :when (seq? form)
          :let  [[op a b] form
                 instance? (and (= 'instance? op) (= 3 (count form)) (symbol? b))
                 target    (if instance? b a)
                 idx       (get idx-of target)
                 schema    (when-not instance? (core-pred-schema op))]
          :when (and (some? idx)
                     (if instance? (symbol? a) (and (= 2 (count form)) (some? schema))))]
      (if instance?
        [:fn/hint qn idx a]
        [:fn/precondition qn idx schema]))))

(defn- call-facts
  "Call-site facts for `body`, resolving each head through `resolver`."
  [qn params body resolver]
  (let [ps (set (keep (fn [p] (let [[k v] (param-kind p)]
                                (when (= :local-symbol k) v)))
                      params))]
    (for [form   (tree-seq seq? seq body)
          :when  (seq? form)
          :let   [callee (res/callee resolver (first form))]
          :when  callee
          [ai a] (map-indexed vector (rest form))
          :when  (and (symbol? a) (contains? ps a))]
      [:code/call qn callee ai a])))

(defn- return-facts
  "Return-shape facts for `body`, one indexed fact per value position.

   `:fn/return-tails` carries how many value positions exist, so assembly can
   refuse a function whose positions are only partly typed."
  [qn body resolver]
  (let [tails (vec (tail-forms (last body)))]
    (concat
     [[:fn/return-tails qn (count tails)]]
     (mapcat
      (fn [idx t]
        (let [lit    (literal-schema t)
              callee (when (seq? t) (res/callee resolver (first t)))]
          (cond-> []
            lit    (conj [:fn/returns-literal qn idx lit])
            callee (conj [:fn/returns-call qn idx callee]))))
      (range) tails))))

(defn- defn-facts
  [ns-sym resolver form]
  (let [qn       (qualify ns-sym (second form))
        arities  (fn-arities form)
        variadic (boolean (some (fn [[params _]] (some #{'&} params)) arities))]
    (concat
     (when variadic [[:fn/variadic qn]])
     (if (not= 1 (count arities))
       (into [[:fn/multi-arity qn]]
             (map (fn [[params _]] [:fn/def qn (count params)]))
             arities)
       (let [[params body] (first arities)]
         (concat [[:fn/def qn (count params)]]
                 (mapcat (fn [i p] (param-facts qn i p)) (range) params)
                 (precondition-facts qn params body)
                 (call-facts qn params body resolver)
                 (return-facts qn body resolver)))))))

(defn defined-qns
  "Qualified-name strings for every `defn` among `forms`."
  [ns-sym forms]
  (into #{}
        (comp (filter defn-form?)
              (map (fn [f] (str (qualify ns-sym (second f))))))
        forms))

(defn facts
  "Code facts for already-read top-level `forms` belonging to `ns-sym`.

   `resolver` resolves call heads. Without one, resolution is same-namespace
   only, so a qualified head never binds to a same-named local def."
  ([ns-sym forms]
   (facts ns-sym forms (res/local-resolver ns-sym (defined-qns ns-sym forms))))
  ([ns-sym forms resolver]
   (into #{}
         (concat
          (mapcat #(defn-facts ns-sym resolver %) (filter defn-form? forms))
          (keep (fn [f]
                  (when (schema-form? f)
                    (when-let [target (res/callee resolver (second f))]
                      [:fn/contract target (nth f 2)])))
                forms)))))

(m/=> param-kind   [:=> [:cat :any] [:maybe [:vector :any]]])
(m/=> defined-qns  [:=> [:cat :any [:sequential :any]] [:set :string]])
(m/=> facts        [:function
                    [:=> [:cat :any [:sequential :any]] [:set :any]]
                    [:=> [:cat :any [:sequential :any] :any] [:set :any]]])
