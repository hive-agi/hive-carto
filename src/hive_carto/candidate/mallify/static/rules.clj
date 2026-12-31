;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.candidate.mallify.static.rules
  "Rules deriving malli function schemas from code facts.

   Two rule sets, split by soundness DIRECTION:

   `sound-rules` derive only over-approximations. A return type flows
   COVARIANTLY — a tail call to `g` returns whatever `g` returns — and a hint or
   destructuring shape states what a parameter is.

   `suggestive-rules` add `param-from-callee`, which flows CONTRAVARIANTLY:
   that a parameter reaches `g`'s first argument bounds what `g` DEMANDS, not
   what the enclosing function accepts. It narrows, so it is kept separate and
   never presented as an over-approximation.

   Return assembly is all-or-nothing: a function whose value positions are not
   all typed abstains rather than emitting the subset it resolved."
  (:require [clojure.core.logic :as l]
            [hive-carto.candidate.mallify.static.lattice :as slat]
            [hive-logic.fixpoint :as fp]
            [hive-logic.rule :as rule]
            [malli.core :as m]
            [hive-carto.artisan.action-algebra.contract :as contract]))

(def hint->schema
  "Type-hint class symbol -> malli schema. A hint outside this table
   contributes `:any`; the class stays on the fact for a richer mapping."
  {'String       :string
   'CharSequence :string
   'long         :int
   'int          :int
   'Long         :int
   'Integer      :int
   'double       :double
   'Double       :double
   'boolean      :boolean
   'Boolean      :boolean})

(defn hint-schema
  [c]
  (get hint->schema c slat/top))

(defn destructure-schema
  [kind]
  (case kind :map :map :seq :sequential slat/top))

(defn arg-schema
  "The `i`th argument schema of a malli `[:=> [:cat ...] _]` form, or nil.

   Reads the shape through `contract/schema-parts`, which tolerates the
   properties map this subsystem itself emits."
  [sch i]
  (when-let [[input _] (contract/schema-parts sch)]
    (when (and (vector? input) (= :cat (first input)))
      (let [args (vec (rest input))]
        (when (and (nat-int? i) (< i (count args)))
          (nth args i))))))

(defn ret-schema
  "The return schema of a malli `[:=> [:cat ...] R]` form, or nil."
  [sch]
  (second (contract/schema-parts sch)))

(def param-from-hint
  (rule/rule
   :param-from-hint :param/type
   (fn [facts]
     (l/run* [pair]
       (l/fresh [f i c fact out]
         (l/== fact [:fn/hint f i c])
         (rule/factso facts fact)
         (l/project [c] (l/== out [:param/type f i (hint-schema c)]))
         (l/== pair [out [fact]]))))
   "A parameter's type hint states what that parameter is."))

(def param-from-destructure
  (rule/rule
   :param-from-destructure :param/type
   (fn [facts]
     (l/run* [pair]
       (l/fresh [f i k fact out]
         (l/== fact [:fn/destructure f i k])
         (rule/factso facts fact)
         (l/project [k] (l/== out [:param/type f i (destructure-schema k)]))
         (l/== pair [out [fact]]))))
   "Destructuring a parameter states its container shape."))

(def param-from-precondition
  (rule/rule
   :param-from-precondition :param/type
   (fn [facts]
     (l/run* [pair]
       (l/fresh [f idx s fact out]
         (l/== fact [:fn/precondition f idx s])
         (rule/factso facts fact)
         (l/== out [:param/type f idx s])
         (l/== pair [out [fact]]))))
   "A :pre assertion about a parameter states what that parameter is."))

(def param-from-callee
  (rule/rule
   :param-from-callee :param/type
   (fn [facts]
     (l/run* [pair]
       (l/fresh [f g ai p i sch c1 c2 c3 out]
         (l/== c1 [:code/call f g ai p])
         (rule/factso facts c1)
         (l/== c2 [:fn/contract g sch])
         (rule/factso facts c2)
         (l/== c3 [:fn/param f i p])
         (rule/factso facts c3)
         (l/project [sch ai]
                    (if-let [t (arg-schema sch ai)]
                      (l/== out [:param/type f i t])
                      l/fail))
         (l/== pair [out [c1 c2 c3]]))))
   "A parameter reaching a contracted callee's argument position takes that
    argument's schema. NARROWING: it bounds the callee's demand, not the
    caller's domain."))

(def return-from-literal
  (rule/rule
   :return-from-literal :return/type
   (fn [facts]
     (l/run* [pair]
       (l/fresh [f idx s fact out]
         (l/== fact [:fn/returns-literal f idx s])
         (rule/factso facts fact)
         (l/== out [:return/type f idx s])
         (l/== pair [out [fact]]))))
   "A value position holding a literal returns that literal's shape."))

(def return-from-callee
  (rule/rule
   :return-from-callee :return/type
   (fn [facts]
     (l/run* [pair]
       (l/fresh [f idx g sch c1 c2 out]
         (l/== c1 [:fn/returns-call f idx g])
         (rule/factso facts c1)
         (l/== c2 [:fn/contract g sch])
         (rule/factso facts c2)
         (l/project [sch]
                    (if-let [r (ret-schema sch)]
                      (l/== out [:return/type f idx r])
                      l/fail))
         (l/== pair [out [c1 c2]]))))
   "A value position holding a call returns what that callee returns."))

(def sound-rules
  "Rules that only ever over-approximate."
  (rule/registry [param-from-hint param-from-destructure param-from-precondition
                  return-from-literal return-from-callee]))

(def suggestive-rules
  "`sound-rules` plus contravariant argument propagation."
  (rule/add sound-rules param-from-callee))

(defn- single
  "The sole `n`th term of a `pred` fact about `qn`, or nil."
  [fx pred qn n]
  (first (into [] (comp (filter #(= qn (second %))) (map #(nth % n)))
               (fp/facts-of fx pred))))

(defn param-schema
  "Joined schema for parameter `i` of `qn`."
  [fx qn i]
  (slat/join-all (into [] (comp (filter #(and (= qn (second %)) (= i (nth % 2))))
                                (map #(nth % 3)))
                       (fp/facts-of fx :param/type))))

(defn return-schema
  "Joined return schema for `qn`, or nil when a value position is untyped."
  [fx qn]
  (when-let [n (single fx :fn/return-tails qn 2)]
    (let [typed (into {} (comp (filter #(= qn (second %)))
                               (map (fn [f] [(nth f 2) (nth f 3)])))
                      (fp/facts-of fx :return/type))]
      (when (= n (count typed))
        (slat/join-all (vals typed))))))

(defn assemble
  "The malli function schema derivable for `qn`, or nil when it abstains.

   Abstains for a multi-arity `defn`, because one function schema cannot
   describe two arg vectors, and for a variadic one, because `[& xs]` admits
   any number of trailing arguments that a fixed `[:cat ...]` would forbid —
   `:fn/def` counts the `&` itself, so a variadic function would otherwise
   assemble as a fixed arity one argument too wide."
  [fx qn]
  (let [arity    (single fx :fn/def qn 2)
        excluded (into #{}
                       (comp (mapcat #(fp/facts-of fx %)) (map second))
                       [:fn/multi-arity :fn/variadic])]
    (when (and arity (not (contains? excluded qn)))
      (when-let [ret (return-schema fx qn)]
        [:=> (into [:cat] (map #(param-schema fx qn %)) (range arity)) ret]))))

(defn- contract-facts
  "`[:fn/contract qn schema]` for every `qn` that assembles one and carries none."
  [fx]
  (let [declared (into #{} (map second) (fp/facts-of fx :fn/contract))]
    (into #{}
          (keep (fn [qn] (when-let [s (assemble fx qn)] [:fn/contract qn s])))
          (into #{} (comp (map second) (remove declared))
                (fp/facts-of fx :fn/def)))))

(defn infer
  "Run `rules` over `seed` to a fixpoint, feeding each contract assembled back
   in so callers may use it, until no new contract appears.

   Returns `{:fixpoint fx :contracts {qn schema} :rounds n}`."
  ([seed] (infer suggestive-rules seed))
  ([rules seed] (infer rules seed {}))
  ([rules seed {:keys [max-rounds] :or {max-rounds 16}}]
   (loop [facts (set seed) round 1]
     (let [fx    (fp/run rules facts)
           fresh (contract-facts fx)
           known (into #{} (filter #(contains? facts %)) fresh)]
       (if (or (= (count fresh) (count known)) (> round max-rounds))
         {:fixpoint  fx
          :rounds    round
          :contracts (into {} (map (fn [[_ qn s]] [qn s]))
                           (fp/facts-of fx :fn/contract))}
         (recur (into facts fresh) (inc round)))))))

(m/=> hint-schema        [:=> [:cat :any] :any])
(m/=> destructure-schema [:=> [:cat :any] :any])
(m/=> arg-schema         [:=> [:cat :any :any] :any])
(m/=> ret-schema         [:=> [:cat :any] :any])
