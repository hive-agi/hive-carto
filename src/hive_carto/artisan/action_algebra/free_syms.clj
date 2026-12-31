;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.free-syms
  "PURE, scope-aware free-symbol analysis over Clojure forms-as-data, for the
   homoiconic extract-effect lowering (`derive/extract-effect-bodies`).

   `free-syms` answers the simple symbols a form reads that it does not bind
   itself; `bound-syms` answers every local a form binds anywhere inside it.
   Qualified symbols are vars, never locals, so neither answer carries them.

   Syntactic, not semantic: it knows the core binding forms (let/loop/fn/
   letfn/for/doseq/the *-let family/binding/with-open/dotimes/catch/case and
   quote) by their unqualified head. A macro that binds locals under another
   name is read as a call, so its bound names read as free: the conservative
   direction for a caller that refuses on doubt."
  (:require [malli.core :as m]))

(def ^:private let-like
  "Heads whose first argument is a [target init ...] binding vector bound in
   sequence, with the rest of the form as the body."
  '#{let let* loop loop* when-let if-let when-some if-some when-first
     binding with-open with-redefs dotimes with-local-vars})

(defn- pattern-syms
  "Every local a destructuring `pattern` binds. `&` is syntax, keywords are
   keys, and an `:or` map's default expressions bind nothing."
  [pattern]
  (cond
    (= '& pattern)          #{}
    (simple-symbol? pattern) #{pattern}
    (map? pattern)          (into #{}
                                  (mapcat (fn [[k v]]
                                            (cond
                                              (= :or k)              (filter simple-symbol? (keys v))
                                              (= :as k)              (pattern-syms v)
                                              (and (keyword? k)
                                                   (vector? v))      (map (comp symbol name) v)
                                              :else                  (pattern-syms k))))
                                  pattern)
    (sequential? pattern)   (into #{} (mapcat pattern-syms) pattern)
    :else                   #{}))

(declare walk)

(defn- walk-all
  "Union of `walk` over `forms` under one `bound` set."
  [forms bound acc]
  (into #{} (mapcat #(walk % bound acc)) forms))

(defn- walk-bindings
  "Free symbols of a sequential binding vector `bvec` followed by `body`. Each
   init sees only the targets bound before it. `for`/`doseq` modifiers
   (:let :when :while) ride along when `modifiers?`."
  [bvec body bound acc modifiers?]
  (loop [pairs (partition-all 2 bvec) bound bound free #{}]
    (if-let [[target init] (first pairs)]
      (cond
        (and modifiers? (= :let target))
        (let [inner (walk-bindings init nil bound acc false)
              syms  (into #{} (comp (partition-all 2) (mapcat (comp pattern-syms first))) init)]
          (vswap! acc into syms)
          (recur (rest pairs) (into bound syms) (into free inner)))

        (and modifiers? (keyword? target))
        (recur (rest pairs) bound (into free (walk init bound acc)))

        :else
        (let [syms (pattern-syms target)]
          (vswap! acc into syms)
          (recur (rest pairs) (into bound syms) (into free (walk init bound acc)))))
      (into free (walk-all body bound acc)))))

(defn- walk-arity
  "Free symbols of one fn arity `([params] body...)`."
  [[params & body] bound acc]
  (let [syms (pattern-syms params)]
    (vswap! acc into syms)
    (walk-all body (into bound syms) acc)))

(defn- walk-fn
  "Free symbols of `(fn name? [params] body...)` or `(fn name? ([p] b)...)`."
  [[_ & more] bound acc]
  (let [[nm more] (if (symbol? (first more)) [(first more) (rest more)] [nil more])
        bound     (cond-> bound nm (conj nm))]
    (if (vector? (first more))
      (walk-arity more bound acc)
      (into #{} (mapcat #(walk-arity % bound acc)) more))))

(def ^:dynamic ^:private *observe-scope* nil)

(defn- walk-seq
  "Free symbols of a list form, dispatching on its head."
  [[head & args :as form] bound acc]
  (let [op (if (and (symbol? head) (= "clojure.core" (namespace head)))
             (symbol (name head))
             head)]
    (cond
      (= 'quote op)                  #{}
      ('#{defn defn-} op)             (let [decls (drop-while #(or (string? %) (map? %)) (rest args))
                                          decls (if (and (seq? (first decls)) (map? (last decls)))
                                                  (butlast decls) decls)]
                                      (walk-fn (cons 'fn decls) bound acc))
      ('#{if-let if-some} op)          (let [[bvec then else] args]
                                       (into (walk-bindings bvec [then] bound acc false)
                                             (walk else bound acc)))
      ('#{binding with-redefs} op)    (walk-all (concat (take-nth 2 (rest (first args)))
                                                       (rest args)) bound acc)
      (let-like op)                   (walk-bindings (first args) (rest args) bound acc false)
      ('#{for doseq} op)               (walk-bindings (first args) (rest args) bound acc true)
      ('#{fn fn*} op)                 (walk-fn form bound acc)
      (= 'letfn op)                   (let [fns   (first args)
                                           names (set (map first fns))
                                           inner (into bound names)]
                                       (vswap! acc into names)
                                       (into (into #{} (mapcat #(walk-fn % inner acc)) fns)
                                             (walk-all (rest args) inner acc)))
      (= 'catch op)                   (let [[_cls e & body] args]
                                       (vswap! acc conj e)
                                       (walk-all body (conj bound e) acc))
      (= 'case op)                    (let [[x & clauses] args]
                                       (into (walk x bound acc)
                                             (walk-all (concat (take-nth 2 (rest clauses))
                                                               (when (odd? (count clauses))
                                                                 [(last clauses)]))
                                                       bound acc)))
      :else                          (walk-all form bound acc))))

(defn- walk
  [form bound acc]
  (when-let [[marker scope] *observe-scope*]
    (when (= marker form)
      (vreset! scope bound)))
  (cond
    (simple-symbol? form) (if (or (contains? bound form) (special-symbol? form)) #{} #{form})
    (seq? form)           (if (seq form) (walk-seq form bound acc) #{})
    (map? form)           (walk-all (concat (keys form) (vals form)) bound acc)
    (coll? form)          (walk-all form bound acc)
    :else                 #{}))

(defn locals-at
  "Return the locals in scope at a unique marker symbol, or nil if the marker is not walked."
  [form marker]
  (let [scope (volatile! nil)]
    (binding [*observe-scope* [marker scope]]
      (walk form #{} (volatile! #{})))
    @scope))

(defn free-syms
  "The simple symbols `form` reads without binding them itself. Special-form
   heads (`do`, `if`, `try` ...) are syntax, not reads."
  [form]
  (walk form #{} (volatile! #{})))

(defn bound-syms
  "Every local `form` binds anywhere inside it."
  [form]
  (let [acc (volatile! #{})]
    (walk form #{} acc)
    @acc))

;; =============================================================================
;; Contracts
;; =============================================================================

(def ^:private Form
  "Any Clojure form, read as data. Generates small binding-shaped forms so the
   walk reaches its let / fn / destructuring branches, not only atoms."
  [:any {:gen/elements ['x '(inc x) '(let [a 1 b a] (+ a b c))
                        '(fn [p & more] (p q more)) '(let [{:keys [k]} m] k)
                        '(loop [i 0] (recur (dec i))) '(do (f y) 1) 42 "s" nil]}])

(m/=> locals-at [:=> [:cat Form [:symbol {:gen/elements ['x 'p 'k 'zz]}]] [:maybe [:set :symbol]]])

(m/=> free-syms [:=> [:cat Form] [:set :symbol]])
(m/=> bound-syms [:=> [:cat Form] [:set :symbol]])
