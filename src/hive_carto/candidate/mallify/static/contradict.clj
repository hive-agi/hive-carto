;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.candidate.mallify.static.contradict
  "Contracts the code itself refutes.

   The inference rules run FORWARD, deriving a schema a function could carry.
   These run the other way: they take a contract a human already declared and
   look for a fact in the same source that the declaration forbids. A hit is a
   bug in code that is already written, not a suggestion about code that is not.

   Every rule here is sound, and soundness comes from using WITNESSES rather
   than inferences. Derived return types over-approximate — a tail call
   inherits its callee's declared return, itself an upper bound — so a derived
   type wider than a declared one proves nothing; it may be imprecision. A
   single literal in a value position proves something: that value IS returned.

   Findings, and the witness each rests on:

     :contradiction/return  a value position holds a literal the declared
                            return type rejects
     :contradiction/arity   the arg vector and the declared :cat disagree on
                            how many arguments there are
     :contradiction/hint    a parameter's type hint denotes a class the
                            declared argument schema rejects

   A hint resolving to `:any` is dropped rather than reported: `hint-schema`
   answers `:any` for a class it has no mapping for, and a declared argument
   narrower than `:any` would then read as a contradiction on every unmapped
   hint. Absence of a mapping is not evidence.

   PURE. Reads facts, emits findings; touches no file and installs nothing."
  (:require [clojure.core.logic :as l]
            [hive-carto.artisan.action-algebra.contract :as contract]
            [hive-carto.candidate.mallify.static.lattice :as slat]
            [hive-carto.candidate.mallify.static.rules :as rules]
            [hive-logic.fixpoint :as fp]
            [hive-logic.rule :as rule]
            [malli.core :as m]))

(defn declared-arity
  "How many arguments the `[:=> [:cat ...] _]` schema `sch` declares, or nil
   when it is not that shape — a `[:function ...]` schema declares several arg
   vectors and is deliberately not answered here."
  [sch]
  (when-let [[input _] (contract/schema-parts sch)]
    (when (and (vector? input) (= :cat (first input)))
      (dec (count input)))))

(def ^:private precise-literals
  "Literal shapes specific enough to refute a declared schema."
  #{:boolean :string :int :double :nil})

(defn precise?
  "True when a derived literal shape can refute a contract at all.

   `literal-schema` answers `:map` / `:vector` / `:set` for a collection
   literal and discards its element structure, so such a shape is always
   COARSER than a structured declared schema. Coarser cannot refute: that the
   value is some map says nothing against a declaration of which map."
  [schema]
  (or (contains? precise-literals schema)
      (and (vector? schema) (= :enum (first schema)))))

(defn decidable
  "`schema` in a form the malli lattice can reason about, or nil.

   A declared schema is very often a SYMBOL naming a schema var in another
   namespace, or a form that builds one at load time. Neither is resolvable
   from source alone, and the lattice answers `false` for everything it cannot
   read — so without this gate every unresolved reference reads as a
   refutation. Unknown is not refuted.

   `[:maybe X]` is rewritten to `[:or :nil X]`: the lattice models `:or` but
   not `:maybe`, and without the rewrite a nil-returning tail refutes its own
   correct `[:maybe ...]` declaration."
  [schema]
  (cond
    (symbol? schema) nil
    (seq? schema)    nil
    (and (vector? schema) (= :maybe (first schema))) (into [:or :nil] (rest schema))
    :else schema))

(defn- variadic-qns
  [facts]
  (into #{} (comp (filter #(= :fn/variadic (first %))) (map second)) facts))

(def return-literal-contradicts
  (rule/rule
   :return-literal-contradicts :contradiction/return
   (fn [facts]
     (l/run* [pair]
       (l/fresh [f idx lit sch c1 c2 out]
         (l/== c1 [:fn/returns-literal f idx lit])
         (rule/factso facts c1)
         (l/== c2 [:fn/contract f sch])
         (rule/factso facts c2)
         (l/project [sch lit]
                    (let [r (some-> (rules/ret-schema sch) decidable)]
                      (if (and (some? r) (precise? lit) (not (slat/admits-all? r lit)))
                        (l/== out [:contradiction/return f idx lit r])
                        l/fail)))
         (l/== pair [out [c1 c2]]))))
   "A value position returns a literal the declared return type rejects."))

(def arity-contradicts
  (rule/rule
   :arity-contradicts :contradiction/arity
   (fn [facts]
     (l/run* [pair]
       (l/fresh [f n sch c1 c2 out]
         (l/== c1 [:fn/def f n])
         (rule/factso facts c1)
         (l/== c2 [:fn/contract f sch])
         (rule/factso facts c2)
         (l/project [sch n]
                    (let [d (declared-arity sch)]
                      (if (and (some? d) (not= d n))
                        (l/== out [:contradiction/arity f n d])
                        l/fail)))
         (l/== pair [out [c1 c2]]))))
   "The arg vector and the declared :cat disagree on argument count."))

(def hint-contradicts
  (rule/rule
   :hint-contradicts :contradiction/hint
   (fn [facts]
     (l/run* [pair]
       (l/fresh [f idx cls sch c1 c2 out]
         (l/== c1 [:fn/hint f idx cls])
         (rule/factso facts c1)
         (l/== c2 [:fn/contract f sch])
         (rule/factso facts c2)
         (l/project [sch cls idx]
                    (let [h (rules/hint-schema cls)
                          a (some-> (rules/arg-schema sch idx) decidable)]
                      (if (and (some? a) (some? h) (not= slat/top h)
                               (not (slat/admits-all? a h)))
                        (l/== out [:contradiction/hint f idx h a])
                        l/fail)))
         (l/== pair [out [c1 c2]]))))
   "A parameter's type hint denotes a class the declared argument rejects."))

(def contradiction-rules
  "Every refutation rule. Each derives a witness, never an approximation."
  {:return-literal-contradicts return-literal-contradicts
   :arity-contradicts          arity-contradicts
   :hint-contradicts           hint-contradicts})

(defn- finding
  "One `:contradiction/*` fact as a reportable row carrying the facts that
   witnessed it, so a reader can check the claim without rerunning the rules.

   Every row names both halves of the disagreement: what the source shows and
   what the contract declares. A row that reported only one half would say a
   contract is wrong without saying what refutes it."
  [fx fact]
  (let [[kind qn a b c] fact
        premises        (some->> (fp/explain fx fact) first :derivation/premises vec)]
    (merge {:contradiction/kind     kind
            :contradiction/qn       qn
            :contradiction/premises (or premises [])}
           (case kind
             :contradiction/return {:contradiction/tail     a
                                    :contradiction/returns  b
                                    :contradiction/declared c}
             :contradiction/arity  {:contradiction/defined  a
                                    :contradiction/declared b}
             :contradiction/hint   {:contradiction/param    a
                                    :contradiction/hinted   b
                                    :contradiction/declared c}
             {}))))

(defn- multi-arity-qns
  [facts]
  (into #{} (comp (filter #(= :fn/multi-arity (first %))) (map second)) facts))

(defn check
  "Contradictions witnessed by `facts`.

   Returns `{:findings [row ...] :fixpoint fx}`. Rows are sorted by qn then
   kind so a scan over a tree is diffable between runs.

   Arity findings are dropped for a multi-arity or variadic `defn`. A
   multi-arity one emits a `:fn/def` per arg vector, so a single `[:=> ...]`
   necessarily disagrees with all but one of them; a variadic one counts the
   `&` as a parameter, so `[& xs]` reads as arity 2. Whether either may carry
   a single `[:=> ...]` at all is a separate question this does not answer."
  ([facts] (check facts contradiction-rules))
  ([facts rule-set]
   (let [rule-set (or rule-set contradiction-rules)
         fx       (fp/run rule-set (set facts))
         exempt   (into (multi-arity-qns facts) (variadic-qns facts))
         derived  (into #{}
                        (mapcat #(fp/facts-of fx %))
                        (distinct (keep :rule/derives (vals rule-set))))
         kept     (remove (fn [[kind qn _ _]]
                            (and (= :contradiction/arity kind) (contains? exempt qn)))
                          derived)]
     {:fixpoint fx
      :findings (vec (sort-by (juxt (comp str :contradiction/qn)
                                    (comp str :contradiction/kind))
                              (map #(finding fx %) kept)))})))

(m/=> declared-arity [:=> [:cat :any] [:maybe :int]])
(m/=> check          [:function
                      [:=> [:cat [:sequential :any]] :map]
                      [:=> [:cat [:sequential :any] [:maybe :map]] :map]])
