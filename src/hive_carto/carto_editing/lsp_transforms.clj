;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;;
;; PORTIONS VENDORED FROM clojure-lsp (https://github.com/clojure-lsp/clojure-lsp)
;; Copyright (c) 2022 clojure-lsp maintainers — MIT License.
;; The edit helpers (single-child?/raise/wrap-around) and the threading /
;; collection transforms below are adapted from clojure_lsp/refactor/edit.clj and
;; refactor/transform.clj: the `db` parameter is dropped and
;; keep-parens-when-threading? is fixed to false. MIT terms apply to those
;; portions; see the clojure-lsp LICENSE.

(ns hive-carto.carto-editing.lsp-transforms
  "Vendored clojure-lsp rewrite-clj micro-refactors, adapted as a pure
   transform port for carto.

   Stratified into three layers:
     1. transforms   — pure `zloc -> [{:range :loc}]` refactors (vendored).
                       `result` projects them to LSP-style {:range :new-text}.
     2. registry     — name -> transform, the Strategy surface `carto transform`
                       dispatches on.
     3. edits-at / apply-edits — pure source-string in, source-string out: locate
                       the form at a cursor, run a transform, splice the edits.

   Positional edits ({:range {:row :col :end-row :end-col} :new-text}) are the
   universal clojure-lsp edit shape; `apply-edits` is the same range-splice an
   LSP client uses. No IO here — the handler owns file read/write + KG sync."
  (:require [clojure.set :as set]
            [clojure.string :as str]
            [rewrite-clj.node :as n]
            [rewrite-clj.zip :as z]
            [malli.core :as m]))

;; ============================================================================
;; Layer 1a — edit helpers (vendored from clojure-lsp refactor/edit.clj, MIT)
;; ============================================================================

(defn single-child?
  [zloc]
  (let [child (z/down zloc)]
    (and child (z/leftmost? child) (z/rightmost? child))))

(defn raise
  "Delete siblings and raise the node at zloc one level up:
   `[1 [2 |3 4]] => [1 |3]`."
  [zloc]
  (if-let [containing (z/up zloc)]
    (z/replace containing (z/node zloc))
    zloc))

(defn wrap-around
  [zloc tag]
  (let [node      (z/node zloc)
        node-meta (meta node)]
    (-> zloc
        (z/replace (-> (case tag
                         :list   (n/list-node [])
                         :vector (n/vector-node [])
                         :set    (n/set-node [])
                         :map    (n/map-node []))
                       (with-meta node-meta)))
        (z/insert-child node))))

;; ============================================================================
;; Layer 1b — transforms (vendored from clojure-lsp refactor/transform.clj, MIT)
;; ============================================================================

(defn result
  "Project [{:range :loc}] zip-edits to [{:range :new-text}] LSP-style edits."
  [zip-edits]
  (mapv (fn [{:keys [loc] :as e}]
          (-> e (assoc :new-text (if loc (z/string loc) "")) (dissoc :loc)))
        zip-edits))

(defn- coll-tag [zloc]
  (get #{:vector :set :list :map} (z/tag zloc)))

(defn change-coll
  "Change the collection at `zloc` to `coll` (:vector|:set|:list|:map)."
  [zloc coll]
  (when (coll-tag zloc)
    (let [node     (z/node zloc)
          children (n/children node)]
      [{:range (meta node)
        :loc   (z/replace zloc (case (keyword coll)
                                 :map    (n/map-node children)
                                 :vector (n/vector-node children)
                                 :set    (n/set-node children)
                                 :list   (n/list-node children)))}])))

(defn cycle-coll
  "Cycle the collection at `zloc`: map -> vector -> set -> list -> map."
  [zloc]
  (when-let [tag (coll-tag zloc)]
    (change-coll zloc (case tag :map :vector, :vector :set, :set :list, :list :map))))

(def ^:private common-var-definition-symbols
  '#{defn defn- def defmacro defmulti defmethod defonce deftest deftype defrecord})

(def ^:private thread-invalid-symbols
  (set/union common-var-definition-symbols
             '#{-> ->> ns :require :import deftest testing comment when if}))

(defn can-thread-list? [zloc]
  (let [zloc (z/skip-whitespace z/up zloc)]
    (and (= (z/tag zloc) :list)
         (not (contains? thread-invalid-symbols (some-> zloc z/next z/sexpr))))))

(defn can-thread? [zloc]
  (let [zloc (z/skip-whitespace z/up zloc)]
    (or (can-thread-list? zloc)
        (and (= (z/tag zloc) :token)
             (= (z/tag (z/up zloc)) :list)
             (not (contains? thread-invalid-symbols (some-> zloc z/up z/next z/sexpr)))))))

(defn- thread-sym
  "clojure-lsp thread-sym with the `db` param dropped (keep-parens fixed false)."
  [zloc sym top-meta]
  (let [movement (if (= '-> sym) z/right (comp z/rightmost z/right))]
    (if-let [first-loc (-> zloc z/down movement)]
      (let [first-node (z/node first-loc)
            zl         (z/left zloc)
            parent-op  (when (z/sexpr-able? zl) (z/sexpr zl))
            threaded?  (= sym parent-op)
            meta-node  (cond-> zloc threaded? z/up :always (-> z/node meta))
            first-col  (+ (count (str sym)) (:col top-meta))
            result-loc (-> first-loc
                           (z/leftmost)
                           (z/edit-> (movement) (z/remove))
                           (z/up)
                           ((fn [loc]
                              (cond-> loc
                                (single-child? loc)
                                (-> z/down raise)

                                threaded?
                                (-> (z/insert-left first-node)
                                    (z/left)
                                    (z/insert-right* (n/spaces first-col))
                                    (z/insert-right* (n/newlines 1))
                                    z/up)

                                (not threaded?)
                                (-> (wrap-around :list)
                                    (z/insert-child (n/spaces first-col))
                                    (z/insert-child (n/newlines 1))
                                    (z/insert-child first-node)
                                    (z/insert-child sym))))))]
        [{:range meta-node :loc result-loc}])
      [])))

(defn thread-first [zloc]
  (when (can-thread? zloc)
    (thread-sym zloc '-> (meta (z/node zloc)))))

(defn thread-last [zloc]
  (when (can-thread? zloc)
    (thread-sym zloc '->> (meta (z/node zloc)))))

(defn thread-all [zloc sym]
  (when (can-thread? zloc)
    (let [zloc     (if (= (z/tag zloc) :list) zloc (z/up zloc))
          top-meta (meta (z/node zloc))
          [{top-range :range} :as res] (thread-sym zloc sym top-meta)]
      (loop [[{:keys [loc]} :as res] res]
        (let [next-loc (z/right (z/down loc))]
          (if (and (can-thread-list? next-loc) (z/right (z/down next-loc)))
            (recur (thread-sym next-loc sym top-meta))
            (assoc-in res [0 :range] top-range)))))))

(defn thread-first-all [zloc] (thread-all zloc '->))
(defn thread-last-all  [zloc] (thread-all zloc '->>))

;; ============================================================================
;; Layer 2 — registry (the Strategy surface `carto transform` dispatches on)
;; ============================================================================

;; NOT vendored: clojure-lsp's unwind-thread is written against its own edit
;; helpers, so these are an original implementation of the inverse. They are
;; pinned by a round-trip property against thread-first-all / thread-last-all.

(def ^:private thread-ops '#{-> ->> some-> some->>})

(defn- threading-loc
  "The enclosing threading form for `zloc`, or nil when there is none."
  [zloc]
  (let [l (if (= :list (z/tag zloc)) zloc (z/skip-whitespace z/up zloc))]
    (when (and l (= :list (z/tag l)))
      (let [op (z/down l)]
        (when (and op (z/sexpr-able? op) (contains? thread-ops (z/sexpr op)))
          l)))))

(defn- thread-kids
  "Non-whitespace child nodes of `node`."
  [node]
  (vec (remove n/whitespace-or-comment? (n/children node))))

(defn- spaced-list
  "List node holding `nodes` separated by single spaces."
  [nodes]
  (n/list-node (vec (interpose (n/spaces 1) nodes))))

(defn unwind-thread
  "Unwind ONE step of the threading form at `zloc`:
   `(-> x (f a) (g b))` => `(-> (f x a) (g b))`. A threading form left with a
   single step collapses to that step. nil when `zloc` is not in a thread."
  [zloc]
  (when-let [tl (threading-loc zloc)]
    (let [node (z/node tl)
          [op-node first-node step-node & rest-nodes] (thread-kids node)]
      (when step-node
        (let [first-pos? (contains? '#{-> some->} (n/sexpr op-node))
              step-kids  (if (= :list (n/tag step-node))
                           (thread-kids step-node)
                           [step-node])
              merged     (if first-pos?
                           (into [(first step-kids) first-node] (rest step-kids))
                           (conj step-kids first-node))
              new-first  (spaced-list merged)
              new-node   (if (seq rest-nodes)
                           (spaced-list (into [op-node new-first] rest-nodes))
                           new-first)]
          [{:range (meta node) :loc (z/replace tl new-node)}])))))

(defn unwind-all
  "Unwind the threading form at `zloc` completely — the inverse of
   thread-first-all / thread-last-all."
  [zloc]
  (when-let [tl (threading-loc zloc)]
    (let [top-range (meta (z/node tl))]
      (loop [cur tl, guard 0]
        (when (<= guard 200)
          (when-let [[{:keys [loc]}] (unwind-thread cur)]
            (if (threading-loc loc)
              (recur loc (inc guard))
              [{:range top-range :loc loc}])))))))

(defn- enclosing-list
  "The enclosing list form for `zloc`, or nil."
  [zloc]
  (let [l (if (= :list (z/tag zloc)) zloc (z/skip-whitespace z/up zloc))]
    (when (and l (= :list (z/tag l))) l)))

(defn cycle-if
  "Toggle between `if` and `cond`:
   `(if c a b)` <-> `(cond c a :else b)`. nil when the form is neither, or
   is a shape the toggle would not round-trip (an `if` with no else, a
   multi-clause `cond`)."
  [zloc]
  (when-let [l (enclosing-list zloc)]
    (let [node (z/node l)
          ks   (thread-kids node)
          op   (when (and (seq ks) (n/sexpr-able? (first ks))) (n/sexpr (first ks)))]
      (cond
        (and (= 'if op) (= 4 (count ks)))
        (let [[_ test then else] ks]
          [{:range (meta node)
            :loc   (z/replace l (spaced-list [(n/token-node 'cond) test then
                                              (n/keyword-node :else) else]))}])

        (and (= 'cond op) (= 5 (count ks))
             (= :else (when (n/sexpr-able? (nth ks 3)) (n/sexpr (nth ks 3)))))
        (let [[_ test then _ else] ks]
          [{:range (meta node)
            :loc   (z/replace l (spaced-list [(n/token-node 'if) test then else]))}])

        :else nil))))

(defn- rebuild-coll
  "Rebuild `parent-node` holding `kid-nodes`, separated by single spaces."
  [parent-node kid-nodes]
  (let [v (vec (interpose (n/spaces 1) kid-nodes))]
    (case (n/tag parent-node)
      :vector (n/vector-node v)
      :set    (n/set-node v)
      :map    (n/map-node v)
      (n/list-node v))))

(defn- drag
  "Swap the element at `zloc` with its `dir` (:forward | :backward) sibling.
   Inside a map the unit is the key/value PAIR, and a cursor on the value
   drags the pair it belongs to."
  [zloc dir]
  (let [target (z/node zloc)
        parent (z/up zloc)]
    (when parent
      (let [pnode (z/node parent)
            ks    (thread-kids pnode)
            idx   (first (keep-indexed #(when (identical? %2 target) %1) ks))]
        (when idx
          (let [stride (if (= :map (n/tag pnode)) 2 1)
                block  (* stride (quot idx stride))
                other  (if (= :forward dir) (+ block stride) (- block stride))]
            (when (and (>= other 0) (<= (+ other stride) (count ks)))
              (let [a      (subvec ks block (+ block stride))
                    b      (subvec ks other (+ other stride))
                    lo     (min block other)
                    hi     (max block other)
                    new-ks (vec (concat (subvec ks 0 lo)
                                        (if (= :forward dir) b a)
                                        (if (= :forward dir) a b)
                                        (subvec ks (+ hi stride))))]
                [{:range (meta pnode)
                  :loc   (z/replace parent (rebuild-coll pnode new-ks))}]))))))))

(defn drag-forward
  "Swap the element at `zloc` with the next sibling (pair-wise inside a map)."
  [zloc]
  (drag zloc :forward))

(defn drag-backward
  "Swap the element at `zloc` with the previous sibling (pair-wise inside a map)."
  [zloc]
  (drag zloc :backward))

(def registry
  "transform-name -> pure `zloc -> [{:range :loc}]` fn."
  {:thread-first     #'thread-first
   :thread-last      #'thread-last
   :thread-first-all #'thread-first-all
   :thread-last-all  #'thread-last-all
   :unwind-thread    #'unwind-thread
   :unwind-all       #'unwind-all
   :cycle-if         #'cycle-if
   :drag-forward     #'drag-forward
   :drag-backward    #'drag-backward
   :cycle-coll       #'cycle-coll})

(defn transform-names [] (vec (sort (map name (keys registry)))))

;; ============================================================================
;; Layer 3 — edits-at + apply-edits (pure source-string in / out)
;; ============================================================================

(defn edits-at
  "Locate the form at cursor (`line`,`col`) in `source` and run transform
   `transform-kw`. Returns [{:range :new-text}] (possibly empty), or nil when
   the transform is unknown or the position resolves to nothing."
  [source line col transform-kw]
  (when-let [f (get registry (keyword transform-kw))]
    (let [zloc (z/of-string source {:track-position? true})
          at   (z/find-last-by-pos zloc [line col])]
      (when at (result (f at))))))

(defn- line-start-offsets
  "0-indexed char offset at which each 1-indexed source line begins."
  [source]
  (loop [lines (str/split source #"\n" -1) off 0 acc []]
    (if (empty? lines)
      acc
      (recur (rest lines) (+ off (count (first lines)) 1) (conj acc off)))))

(defn- pos->offset [starts row col]
  (+ (nth starts (dec row)) (dec col)))

(defn apply-edits
  "Apply LSP-style range edits [{:range {:row :col :end-row :end-col} :new-text}]
   to `source`, returning the new source. Edits are spliced end-first so earlier
   offsets stay valid (`:end-col` is exclusive, matching rewrite-clj position
   meta)."
  [source edits]
  (let [starts (line-start-offsets source)]
    (reduce (fn [s {:keys [range new-text]}]
              (let [{:keys [row col end-row end-col]} range
                    b (pos->offset starts row col)
                    e (pos->offset starts end-row end-col)]
                (str (subs s 0 b) new-text (subs s e))))
            source
            (sort-by (fn [{r :range}] [(- (:row r)) (- (:col r))]) edits))))

;; ============================================================================
;; Contracts. A zloc is a rewrite-clj zipper location; its generator is a pool
;; of positioned locations over sources that reach every transform's apply
;; and refuse branches (calls, nested calls, threads, if/cond, collections,
;; map pairs, top-level tokens).
;; ============================================================================

(def ^:private gen-sources
  ["(f (g x) y)" "(-> x (f a) (g b))" "(->> x (map f) (filter p))" "(if c a b)"
   "(cond c a :else b)" "[1 2 3]" "{:a 1 :b 2}" "#{1 2}" "(defn f [x] x)" "x"])

(defn- gen-locs
  "Every location of every pool source, position-tracked."
  []
  (into []
        (mapcat (fn [s]
                  (->> (z/of-string s {:track-position? true})
                       (iterate z/next)
                       (take-while (complement z/end?))
                       (take 12))))
        gen-sources))

(def Zloc
  "A rewrite-clj zipper location."
  [:fn {:error/message "a rewrite-clj zipper location"
        :gen/elements (gen-locs)}
   #(and (map? %) (some? (z/node %)))])

(def Range
  "rewrite-clj position metadata: 1-indexed, end-col exclusive."
  [:map [:row :int] [:col :int] [:end-row :int] [:end-col :int]])

(def ZipEdits
  "A transform's answer: [{:range :loc}], or nil when it does not apply."
  [:maybe [:vector [:map [:range [:maybe :map]] [:loc [:maybe Zloc]]]]])

(def LspEdit
  "An LSP-style positional edit."
  [:map [:range [:maybe :map]] [:new-text :string]])

(def Source
  "Parseable Clojure source text."
  [:string {:gen/elements gen-sources}])

(def TransformName
  "A registry key, as a keyword or string; other names are unknown."
  [:or [:enum :thread-first :thread-last :thread-first-all :thread-last-all
        :unwind-thread :unwind-all :cycle-if :drag-forward :drag-backward
        :cycle-coll :no-such]
   [:string {:gen/elements ["cycle-coll" "unwind-all" "bogus"]}]])

(def CollTag
  "A collection kind."
  [:enum :list :vector :set :map])

(m/=> single-child? [:=> [:cat Zloc] [:maybe :boolean]])
(m/=> raise [:=> [:cat Zloc] Zloc])
(m/=> wrap-around [:=> [:cat Zloc CollTag] Zloc])
(m/=> result [:=> [:cat [:maybe [:sequential [:map [:loc {:optional true} [:maybe Zloc]]]]]] [:vector map?]])
(m/=> change-coll [:=> [:cat Zloc CollTag] ZipEdits])
(m/=> cycle-coll [:=> [:cat Zloc] ZipEdits])
(m/=> can-thread-list? [:=> [:cat Zloc] :boolean])
(m/=> can-thread? [:=> [:cat Zloc] :boolean])
(m/=> thread-first [:=> [:cat Zloc] ZipEdits])
(m/=> thread-last [:=> [:cat Zloc] ZipEdits])
(m/=> thread-all [:=> [:cat Zloc [:enum '-> '->>]] ZipEdits])
(m/=> thread-first-all [:=> [:cat Zloc] ZipEdits])
(m/=> thread-last-all [:=> [:cat Zloc] ZipEdits])
(m/=> unwind-thread [:=> [:cat Zloc] ZipEdits])
(m/=> unwind-all [:=> [:cat Zloc] ZipEdits])
(m/=> cycle-if [:=> [:cat Zloc] ZipEdits])
(m/=> drag-forward [:=> [:cat Zloc] ZipEdits])
(m/=> drag-backward [:=> [:cat Zloc] ZipEdits])
(m/=> transform-names [:=> [:cat] [:vector :string]])
(m/=> edits-at [:=> [:cat Source [:int {:min 1 :max 3}] [:int {:min 1 :max 30}] TransformName]
                [:maybe [:vector LspEdit]]])
(def SourceWithEdits
  "A source and edits whose ranges lie inside it (1-indexed, as `edits-at`
   produces them against that same source): `apply-edits`' real domain. A
   range outside the source throws IndexOutOfBounds by design."
  [:cat
   {:gen/fmap (fn [[s col t]] [s (or (edits-at s 1 col t) [])])
    :gen/schema [:tuple Source [:int {:min 1 :max 12}] TransformName]}
   :string [:sequential [:map [:range Range] [:new-text :string]]]])

(m/=> apply-edits [:=> SourceWithEdits :string])
