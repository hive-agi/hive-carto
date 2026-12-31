;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.mutants.operators
  "The open registry of mutation operators.

   An operator is a value map {:id keyword :doc string :applies? (loc -> bool)
   :mutate (loc -> seq of edits)}: `:applies?` is asked of every code
   location, and `:mutate` answers its edits, each built with `edit`:
   {:target loc :node replacement-node :at focus-loc?}. `:target` is `loc`
   itself or a descendant of it and is the node replaced (its position is
   the mutant's :mutant/line and :mutant/col); the optional `:at` is the
   child of `:target` the edit is about (a dropped element, the first form
   of a collapsed body) and becomes :mutant/at-line and :mutant/at-col,
   which default to the target's. Adding an operator is adding one entry
   to `registry`; callers may pass their own registry map. Pure."
  (:require [hive-carto.cartography.mutants.syntax :as sx]
            [rewrite-clj.node :as n]
            [rewrite-clj.zip :as z]))

(defn edit
  "One operator edit: replace the `target` loc with the rewrite-clj `node`,
   optionally focused on the child loc `at`."
  ([target node] {:target target :node node})
  ([target node at] (cond-> (edit target node) at (assoc :at at))))

(defn- core-symbol-name
  "Name of an unqualified or clojure.core-qualified symbol token loc, else nil."
  [loc]
  (when-let [s (sx/token-symbol loc)]
    (when (contains? #{nil "clojure.core"} (namespace s))
      (name s))))

(def ^:private comparison-flips
  {"<" "<=" "<=" "<" ">" ">=" ">=" ">" "=" "not=" "not=" "="})

(def flip-comparison
  "Replace a comparison head: < <-> <=, > <-> >=, = <-> not=."
  {:id       :flip-comparison
   :doc      "< <-> <=, > <-> >=, = <-> not= in call position"
   :applies? (fn [loc]
               (and (= :list (z/tag loc))
                    (contains? comparison-flips
                               (core-symbol-name (first (sx/elements loc))))))
   :mutate   (fn [loc]
               (let [head (first (sx/elements loc))]
                 [(edit head (n/token-node (symbol (comparison-flips (core-symbol-name head)))))]))})

(defn- head-in?
  "True when `loc` is a list whose core head name is in `names` and that has
   at least `min-els` elements."
  [names min-els loc]
  (and (= :list (z/tag loc))
       (contains? names (core-symbol-name (first (sx/elements loc))))
       (<= min-els (count (sx/elements loc)))))

(defn- negated
  "Node for the negation of the test loc `t`: the inner form of a `(not x)`,
   else `(not t)`."
  [t]
  (if (and (= :list (z/tag t))
           (= "not" (core-symbol-name (first (sx/elements t))))
           (= 2 (count (sx/elements t))))
    (z/node (second (sx/elements t)))
    (n/list-node [(n/token-node 'not) (n/spaces 1) (z/node t)])))

(def negate-if-test
  "Wrap the test of if/when/if-not/when-not in (not ..), or unwrap a (not ..)."
  {:id       :negate-if-test
   :doc      "if/when/if-not/when-not test -> (not test); (not x) -> x"
   :applies? (partial head-in? #{"if" "when" "if-not" "when-not"} 3)
   :mutate   (fn [loc]
               (let [t (second (sx/elements loc))]
                 [(edit t (negated t))]))})

(def swap-if-branches
  "Exchange the then and else branches of a two-branch if/if-not."
  {:id       :swap-if-branches
   :doc      "(if t a b) -> (if t b a)"
   :applies? (fn [loc] (and (head-in? #{"if" "if-not"} 4 loc)
                            (= 4 (count (sx/elements loc)))))
   :mutate   (fn [loc] [(edit loc (sx/swap-elements (z/node loc) 2 3))])})

(defn- body->nil
  "Edit replacing the elements of list `loc` from index `start` on with nil:
   the lone body form itself when there is one, else the whole list, reported
   at its first body form."
  [loc start]
  (let [els (sx/elements loc)]
    (if (= (inc start) (count els))
      [(edit (nth els start) (n/token-node nil))]
      (let [nd (z/node loc)]
        [(edit loc
               (n/replace-children nd (conj (sx/children-through nd (dec start))
                                            (n/spaces 1) (n/token-node nil)))
               (nth els start))]))))

(def drop-when-body
  "Replace the whole body of a when/when-not with nil."
  {:id       :drop-when-body
   :doc      "(when t body...) -> (when t nil)"
   :applies? (partial head-in? #{"when" "when-not"} 3)
   :mutate   (fn [loc] (body->nil loc 2))})

(defn- defn-arities
  "[[arity-loc body-start-index] ...] for a defn/defn- list loc: the loc
   holding a params vector and the element index its body starts at."
  [loc]
  (let [els  (sx/elements loc)
        tail (sx/drop-def-header (sx/head-name loc) els)]
    (if (= :vector (some-> (first tail) z/tag))
      [[loc (inc (- (count els) (count tail)))]]
      (for [a tail
            :when (and (= :list (z/tag a)) (= :vector (some-> (first (sx/elements a)) z/tag)))]
        [a 1]))))

(def return-nil
  "Replace each defn arity's body with nil."
  {:id       :return-nil
   :doc      "defn arity body -> nil"
   :applies? (partial head-in? #{"defn" "defn-"} 3)
   :mutate   (fn [loc]
               (for [[a start] (defn-arities loc)
                     :when (< start (count (sx/elements a)))
                     edit (body->nil a start)]
                 edit))})

(def ^:private literal-swaps
  "Literal source text -> the value it swaps to."
  {"0" 1 "1" 0 "true" false "false" true "\"\"" "x" "\"x\"" ""})

(def replace-literal
  "Swap a literal: 0 <-> 1, true <-> false, \"\" <-> \"x\"."
  {:id       :replace-literal
   :doc      "0 <-> 1, true <-> false, \"\" <-> \"x\""
   :applies? (fn [loc] (and (= :token (z/tag loc))
                            (contains? literal-swaps (z/string loc))))
   :mutate   (fn [loc]
               [(edit loc (n/coerce (literal-swaps (z/string loc))))])})

(def remove-coll-element
  "Drop one element of a vector, set or map literal (one entry for a map)."
  {:id       :remove-coll-element
   :doc      "drop one element of a [] #{} {} literal"
   :applies? (fn [loc] (and (#{:vector :set :map} (z/tag loc))
                            (seq (sx/elements loc))))
   :mutate   (fn [loc]
               (let [els  (sx/elements loc)
                     step (if (= :map (z/tag loc)) 2 1)]
                 (for [i (range 0 (count els) step)
                       :when (< (+ i step -1) (count els))]
                   (edit loc (sx/remove-elements (z/node loc) i (+ i step -1)) (nth els i)))))})

(def registry
  "Default operator registry: operator id -> operator value map, in a stable
   order."
  (into (array-map)
        (map (juxt :id identity))
        [flip-comparison negate-if-test swap-if-branches replace-literal
         drop-when-body return-nil remove-coll-element]))
