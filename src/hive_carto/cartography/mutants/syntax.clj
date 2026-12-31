;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.mutants.syntax
  "Pure rewrite-clj zipper helpers for the mutant generator: element access,
   head-symbol reading, and the walk that yields the mutable code locations
   of one top-level form.

   Contract: every fn takes and returns rewrite-clj zippers or nodes built
   with :track-position? true; nothing reads files or evaluates code."
  (:require [rewrite-clj.node :as n]
            [rewrite-clj.zip :as z]))

(defn elements
  "Vector of the non-whitespace, non-comment, non-uneval child locs of `loc`;
   [] for a leaf."
  [loc]
  (if (n/inner? (z/node loc))
    (->> (z/down loc)
         (iterate z/right)
         (take-while some?)
         (remove #(= :uneval (z/tag %)))
         vec)
    []))

(defn token-symbol
  "The symbol a token loc holds, or nil for any other node."
  [loc]
  (when (and loc (= :token (z/tag loc)))
    (let [v (:value (z/node loc))]
      (when (symbol? v) v))))

(defn string-literal?
  "True when `loc` is a string literal (single- or multi-line)."
  [loc]
  (boolean (and loc (instance? rewrite_clj.node.stringz.StringNode (z/node loc)))))

(defn head-name
  "Unqualified name string of the head symbol of a list or `#()` loc, or nil."
  [loc]
  (when (and loc (#{:list :fn} (z/tag loc)))
    (some-> (first (elements loc)) token-symbol name)))

(defn unwrap-meta
  "The annotated target loc of a ^meta loc, through every stacked metadata
   level (`^:a ^:b x` yields `x`); any other loc unchanged."
  [loc]
  (if (and loc (= :meta (z/tag loc)))
    (recur (last (elements loc)))
    loc))

(defn clj-branch
  "For a reader-conditional loc `#?(...)` / `#?@(...)`, the loc of its :clj
   branch form, or nil when it has none. nil for any other loc."
  [loc]
  (when (= :reader-macro (z/tag loc))
    (let [[mark body] (elements loc)]
      (when (and mark body (#{"?" "?@"} (z/string mark)) (= :list (z/tag body)))
        (->> (partition 2 (elements body))
             (some (fn [[k v]] (when (= ":clj" (z/string k)) v))))))))

(def ^:private doc-heads #{"defn" "defn-" "defmacro" "defmulti"})

(def ^:private value-def-heads #{"def" "defonce"})

(def ^:private fn-heads #{"defn" "defn-" "defmacro" "fn" "fn*" "bound-fn" "defmethod"})

(def default-binding-heads
  "Head names whose second element is a binding vector: names at even
   positions, code at odd ones. The walk's default; callers may pass their
   own set."
  #{"let" "loop" "binding" "with-open" "with-redefs" "when-let" "if-let"
    "when-some" "if-some" "when-first" "doseq" "for" "dotimes"
    "with-local-vars" "letfn" "let-ok" "go-loop" "are"})

(def ^:private impl-heads
  #{"defrecord" "deftype" "reify" "extend-type" "extend-protocol" "proxy"})

(def skipped-heads
  "Head names whose whole list is data, not mutable code."
  #{"quote" "comment" "=>" "defprotocol" "definterface" "ns"})

(defn drop-def-header
  "Elements of a def-like list (head name `h`, elements `els`) after its
   head, name, dispatch value (defmethod), docstring and attr-map."
  [h els]
  (let [body (drop 2 els)
        body (if (= "defmethod" h) (drop 1 body) body)
        doc? (and (contains? (into doc-heads value-def-heads) h)
                  (> (count body) 1)
                  (string-literal? (first body)))
        body (if doc? (rest body) body)]
    (if (and (doc-heads h) (> (count body) 1) (= :map (z/tag (first body))))
      (rest body)
      body)))

(defn- fn-body-children
  "Code elements of a fn tail: a params vector (optionally ^hinted) then
   body, or arity lists."
  [tail]
  (if (= :vector (some-> (first tail) unwrap-meta z/tag))
    (rest tail)
    (mapcat (fn [arity]
              (if (= :list (z/tag arity)) (rest (elements arity)) []))
            tail)))

(defn- impl-method-bodies
  "Code elements of the method specs among `specs` (the elements of an
   implementation form after its head): every arity's body of each
   `(name [params] body*)` or `(name ([params] body*)+)` list; non-list
   specs (protocol names, types, field and arg vectors) contribute none."
  [specs]
  (mapcat #(when (= :list (z/tag %)) (fn-body-children (rest (elements %)))) specs))

(defn- binding-values
  "Value-position elements of a binding vector loc (odd indices); a `:let`
   modifier's vector is read as a nested binding vector."
  [vloc]
  (->> (partition-all 2 (elements vloc))
       (mapcat (fn [[k v]]
                 (cond (nil? v) []
                       (and (= ":let" (z/string k)) (= :vector (z/tag v))) (binding-values v)
                       :else [v])))))

(defn- list-code-children
  "Code-position elements of a list loc, by its head; `binding-heads` names
   the heads whose second element is a binding vector."
  [binding-heads loc]
  (let [els (elements loc)
        h   (head-name loc)]
    (cond
      (contains? skipped-heads h) []
      (or (doc-heads h) (value-def-heads h) (= "defmethod" h))
      (let [body (drop-def-header h els)]
        (if (fn-heads h) (fn-body-children body) body))
      (#{"fn" "fn*" "bound-fn"} h)
      (let [tail (rest els)]
        (fn-body-children (if (token-symbol (first tail)) (rest tail) tail)))
      (= "letfn" h)
      (concat (when-let [bv (second els)]
                (mapcat #(when (= :list (z/tag %)) (fn-body-children (rest (elements %))))
                        (elements bv)))
              (drop 2 els))
      (contains? binding-heads h)
      (let [bv (second els)]
        (concat (when (= :vector (some-> bv z/tag)) (binding-values bv))
                (drop 2 els)))
      (impl-heads h)
      (impl-method-bodies (rest els))
      (= "case" h)
      (let [[_ expr & clauses] els]
        (concat (when expr [expr])
                (map second (partition 2 clauses))
                (when (odd? (count clauses)) [(last clauses)])))
      :else els)))

(defn code-children
  "Child locs of `loc` that are code: metadata maps, quoted and syntax-quoted
   data, uneval'd forms, docstrings, param and binding-name vectors,
   non-:clj reader-conditional branches and the bodies of comment, ns, quote,
   m/=> and protocol declarations are excluded. Options: :binding-heads (head
   names that take a binding vector, default `default-binding-heads`)."
  ([loc] (code-children {} loc))
  ([{:keys [binding-heads] :or {binding-heads default-binding-heads}} loc]
   (case (z/tag loc)
     :meta                 [(unwrap-meta loc)]
     :reader-macro         (if-let [b (clj-branch loc)] [b] [])
     :list                 (list-code-children binding-heads loc)
     (:fn :vector :set :map :forms) (elements loc)
     [])))

(defn code-locs
  "Pre-order vector of `loc` and every code location under it, following
   `code-children` with the same options."
  ([loc] (code-locs {} loc))
  ([opts loc]
   (into [loc] (mapcat #(code-locs opts %)) (code-children opts loc))))

(defn- element-node?
  [nd]
  (not (or (n/whitespace-or-comment? nd) (= :uneval (n/tag nd)))))

(defn element-indices
  "Indices into (n/children nd) of the element (non-whitespace, non-comment,
   non-uneval) children of the inner node `nd`."
  [nd]
  (into [] (keep-indexed (fn [i c] (when (element-node? c) i))) (n/children nd)))

(defn children-through
  "Child nodes of `nd` up to and including its `k`-th element (0-based)."
  [nd k]
  (let [cs (vec (n/children nd))]
    (subvec cs 0 (inc (nth (element-indices nd) k)))))

(defn swap-elements
  "Inner node `nd` with its `i`-th and `j`-th elements exchanged; the
   whitespace between them is kept."
  [nd i j]
  (let [cs  (vec (n/children nd))
        idx (element-indices nd)
        a   (nth idx i)
        b   (nth idx j)]
    (n/replace-children nd (assoc cs a (nth cs b) b (nth cs a)))))

(defn remove-elements
  "Inner node `nd` without its elements `a`..`b` (0-based, inclusive) and the
   whitespace that separated them from their neighbours on one side."
  [nd a b]
  (let [cs  (vec (n/children nd))
        idx (element-indices nd)
        [from to] (cond
                    (pos? a)               [(inc (nth idx (dec a))) (inc (nth idx b))]
                    (< (inc b) (count idx)) [0 (nth idx (inc b))]
                    :else                  [0 (count cs)])]
    (n/replace-children nd (into (subvec cs 0 from) (subvec cs to)))))

(defn top-level-loc
  "The ancestor of `loc` (or `loc` itself) that is a direct child of the root."
  [loc]
  (loop [l loc]
    (let [up (z/up l)]
      (if (or (nil? up) (= :forms (z/tag up))) l (recur up)))))
