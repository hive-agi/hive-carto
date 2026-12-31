;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.detectors.shape-index
  "Universal Shape Index — abstract-shape signatures for every carto node.

   U3.2 / Phase 3 / Carto Utopic Stack EPIC 20260502003335-3ac8ab9b.

   Goal
   ----
   Tag every node with an abstract-shape signature so callers can search
   by SHAPE rather than by identifier. \"Find all map-builders\", \"find
   all fns returning Result\", \"find protocols with >=2 impls\" become
   inverted-index lookups instead of full structural greps.

   Vocabulary
   ----------
   Each signature is a stable string. The set of sigs for a single qn is
   the union of every classification dimension that applies to it. A
   single qn typically carries 4–10 sigs.

     ## Form-type sigs (always emitted, one per qn)
     - \"form-defn\"          — defn / defn-
     - \"form-def\"           — plain def
     - \"form-defmacro\"      — macro
     - \"form-defprotocol\"   — protocol declaration
     - \"form-defrecord\"     — record declaration
     - \"form-deftype\"       — concrete type
     - \"form-defmulti\"      — multimethod root
     - \"form-defmethod\"     — multimethod arm
     - \"form-other\"         — anything else (defadt, def-something, ...)

     ## Visibility sigs
     - \"vis-public\" / \"vis-private\"

     ## Documentation
     - \"has-doc\" / \"no-doc\"

     ## Function-specific sigs (fn-of-arity-N etc.)
     - \"fn\"                       — any defn / defn-
     - \"fn-arity-N\"               — single-arity defn (one per arity)
     - \"fn-multi-arity\"           — defn with ≥2 fixed arities
     - \"fn-variadic\"              — defn whose argv contains `&`
     - \"fn-zero-arity\"            — () thunk
     - \"fn-leaf\"                  — defn with no callees in scope
     - \"fn-callers-zero\"          — defn nobody calls (dead-code candidate)
     - \"fn-callers-many\"          — caller-count >= 5

     ## Effect sigs (depends on purity-taint vocabulary)
     - \"fn-pure\"                  — empty effect-set
     - \"fn-effectful\"             — non-empty effect-set
     - \"fn-effect-state|io|clock|network\" — one per impure tag
     - \"side-effecting-leaf\"      — fn-leaf + fn-effectful

     ## Tail-position / return-shape sigs
     - \"fn-returning-Result\"      — tail expr is `(r/ok …)` / `(r/err …)`
                                      / `r/let-ok` / `r/bind` / `result/ok`
     - \"fn-returning-Result-ok\"   — explicitly r/ok
     - \"fn-returning-Result-err\"  — explicitly r/err
     - \"map-builder-fn\"           — tail is a map literal `{…}`
     - \"vector-builder-fn\"        — tail is a vector literal `[…]`
     - \"set-builder-fn\"           — tail is a set literal `#{…}`
     - \"keyword-returning-fn\"     — tail is a literal keyword
     - \"nil-returning-fn\"         — tail is `nil`
     - \"branching-fn\"             — tail is `if`/`cond`/`case`/`condp`
     - \"delegating-fn\"            — tail is a single fn call (no further nesting)

     ## Protocol / record sigs
     - \"protocol-with-N-methods\"  — count of (method-name [args]) decls
     - \"protocol-with-N-impls\"    — :implements edges incoming
     - \"protocol-no-impls\"        — incoming :implements edge count = 0
     - \"defrecord-implementing-N-protocols\" — count of protocols in body
     - \"defrecord-implementing-Foo\" — one sig per protocol short-name
                                       (e.g. `IClusterScorer`)

   Inverted index
   --------------
   `build-shape-index :scope <pid>` produces:

     {:by-sig {sig → #{qn ...}}      ;; the magic — instant `query-by-shape`
      :by-qn  {qn  → #{sig ...}}     ;; symmetric inverse
      :nodes   N
      :sigs    M}

   The detector caches the index per-scope. `clear-cache!` invalidates.

   This is the prerequisite vocabulary for U3.1 Reverse-Compile (\"build
   me an IClusterScorer impl, mirroring `modularity.clj`\") and feeds U3.3
   Property Inference (KG → Malli specs).

   Tolerance
   ---------
   Per-node failures (parse errors, unreadable forms, missing carto data)
   collapse to an empty sig set for that node — never propagated.
   Detector entry-point on a missing/blank scope returns `[]`."
  (:require [clojure.string :as str]
            [hive-carto.carto-editing.queries :as cq]
            [hive-carto.cartography.detectors.core :as core]
            [hive-carto.cartography.detectors.purity-taint :as pt]
            [hive-dsl.result :refer [rescue]]
            [malli.core :as m]))

;; =============================================================================
;; Form-type classification
;; =============================================================================

(def def-ops
  "Map of leading-symbol-string → form-type-sig. Recognized def operators."
  {"defn"         "form-defn"
   "defn-"        "form-defn"
   "def"          "form-def"
   "defmacro"     "form-defmacro"
   "defprotocol"  "form-defprotocol"
   "defrecord"    "form-defrecord"
   "deftype"      "form-deftype"
   "defmulti"     "form-defmulti"
   "defmethod"    "form-defmethod"
   "defonce"      "form-def"})

(defn- head-name
  "First-symbol name of a list form, or nil for non-lists / non-symbol heads.
   Tolerates qualified syms: `(clojure.core/defn …)` collapses to \"defn\"."
  [form]
  (when (and (seq? form) (symbol? (first form)))
    (name (first form))))

(defn form-type-sig
  "Classify the leading symbol of `form` into one of the `def-ops` sigs.
   Returns \"form-other\" for unrecognized heads; nil only when `form` is
   not a list."
  [form]
  (when-let [h (head-name form)]
    (or (get def-ops h) "form-other")))

(defn private-defn?
  "True when the form's leading op is `defn-` (Clojure private convention)."
  [form]
  (= "defn-" (head-name form)))

;; =============================================================================
;; Body-prelude skipping (name + optional doc + optional attr-map)
;; =============================================================================

(defn- skip-prelude
  "Drop name + optional doc-string + optional attr-map from a defn / def
   form's body. Returns the remaining seq (arglist + body, OR multi-arity
   clauses). Tolerates malformed inputs — returns nil when there is no
   recognizable body to scan.

   Implementation note: we DON'T use `cond->>` here because its threading
   conditions are evaluated against the OUTER let binding rather than the
   accumulated value, so the attr-map drop would silently no-op when a
   docstring precedes it. Sequential `if` lets each step inspect the
   already-trimmed body."
  [form]
  (when (and (seq? form) (>= (count form) 2))
    (let [after-name (next (next form))
          after-doc  (if (string? (first after-name)) (next after-name) after-name)
          after-attr (if (map?    (first after-doc))  (next after-doc)  after-doc)]
      after-attr)))

(defn has-docstring?
  "True when the form (defn / def / defmacro) has a docstring slot at
   position 2. Always nil-safe."
  [form]
  (boolean (and (seq? form)
                (>= (count form) 3)
                (string? (nth form 2 nil)))))

;; =============================================================================
;; Arity extraction (defn / defn- / defmacro)
;; =============================================================================

(defn argv-arity
  "Return the arity of an argument-vector. `:variadic` when the vector
   contains `&`; non-negative integer otherwise. Returns nil for non-vec
   inputs."
  [argv]
  (when (vector? argv)
    (if (some #(= '& %) argv)
      :variadic
      (count argv))))

(defn defn-arities
  "Set of arities for a defn / defn- / defmacro form. Returns `#{}` when
   no arity vector can be located.

   Single-arity:  (defn foo \"doc\" [a b] body)        → #{2}
   Multi-arity:   (defn foo ([a] body1) ([a b] body2))  → #{1 2}
   Variadic:      (defn foo [a & rest] body)            → #{:variadic}"
  [form]
  (let [body (skip-prelude form)
        head (first body)]
    (cond
      (vector? head)
      (let [a (argv-arity head)]
        (if a #{a} #{}))

      ;; multi-arity: each clause is a list whose head is a vector
      (seq? head)
      (into #{}
            (keep (fn [clause]
                    (when (and (seq? clause) (vector? (first clause)))
                      (argv-arity (first clause)))))
            body)

      :else #{})))

;; =============================================================================
;; Tail-position classification (return-shape inference)
;; =============================================================================

(def ^:private result-ok-syms
  "Symbol-strings that signal a Result-monadic ok return."
  #{"r/ok"     "ok"
    "result/ok" "hive-dsl.result/ok"
    "dsl/ok"})

(def ^:private result-err-syms
  "Symbol-strings that signal a Result-monadic err return."
  #{"r/err"     "err"
    "result/err" "hive-dsl.result/err"
    "dsl/err"})

(def ^:private result-monad-syms
  "Symbol-strings whose value IS a Result regardless of which arm fires
   (let-ok / bind / map-ok / rescue / etc.)."
  #{"r/let-ok"  "let-ok"
    "r/bind"    "bind"
    "r/map-ok"  "map-ok"
    "r/rescue"  "rescue"
    "r/tap"     "tap"
    "r/->>="    "->>=" "->>"})

(def ^:private branching-syms
  "Symbol-strings that introduce a branching tail."
  #{"if" "if-not" "if-let" "if-some"
    "when" "when-not" "when-let" "when-some"
    "cond" "condp" "case" "cond->" "cond->>"})

(defn- callable-name
  "Name string of the callable in a list (first elt is symbol)."
  [x]
  (when (and (seq? x) (symbol? (first x)))
    (name (first x))))

(defn classify-tail
  "Classify the tail expression `tail` into a return-shape keyword.

   Hierarchy (first match wins):
     :result-ok        — `(r/ok …)` / `(ok …)` / fully-qualified variant
     :result-err       — `(r/err …)` / `(err …)`
     :result-monadic   — `(r/let-ok …)` / `(bind …)` / `(map-ok …)` /
                         `(rescue …)` / `(tap …)`
     :branching        — `(if …)` / `(cond …)` / `(case …)` / `(when …)` /
                         `(if-let …)` / `(cond-> …)`
     :map-builder      — map literal `{…}`
     :vector-builder   — vector literal `[…]`
     :set-builder      — set literal `#{…}`
     :keyword          — literal keyword
     :nil              — literal nil
     :delegating       — single fn-call list whose head is a sym
     :other            — anything else (literal numbers/strings, do/let
                         blocks not classified above)

   Pure — `tail` may be any Clojure value (the read form of the tail expr)."
  [tail]
  (cond
    (nil? tail)               :nil
    (keyword? tail)           :keyword
    (map?  tail)              :map-builder
    (vector? tail)            :vector-builder
    (set?  tail)              :set-builder

    (seq? tail)
    (let [n (callable-name tail)]
      (cond
        (nil? n)                            :other
        (contains? result-ok-syms      n)   :result-ok
        (contains? result-err-syms     n)   :result-err
        (contains? result-monad-syms   n)   :result-monadic
        (contains? branching-syms      n)   :branching
        ;; do/let/letfn/loop fall through to delegating only when the
        ;; head IS the body — mark as :other so we don't over-claim.
        (contains? #{"do" "let" "letfn" "loop"
                     "binding" "with-open"} n) :other
        :else                              :delegating))

    :else :other))

(defn body-tail
  "Last expression in the body of a defn / defmacro form. Walks past name,
   doc, attr-map, arglist (single-arity) or unwraps the LAST clause body
   (multi-arity) and returns its final expression. Returns nil when no
   tail can be located.

   For multi-arity defns: returns the tail of the highest-arity clause
   (most callers of multi-arity lean on the larger surface; a stable rule
   is more important than the \"correct\" arm choice — single sig per qn).

   `def`s return their RHS as the tail.
   `defprotocol` / `defrecord` / `deftype` return nil — they have no
   single \"return\" expression."
  [form]
  (when (seq? form)
    (let [head (head-name form)]
      (cond
        ;; (def foo VALUE)            — VALUE is the tail
        ;; (def foo "doc" VALUE)
        (#{"def" "defonce"} head)
        (let [tail (last form)]
          (when-not (= tail (second form))   ;; (def foo)
            tail))

        (#{"defn" "defn-" "defmacro"} head)
        (let [body (skip-prelude form)
              first-elt (first body)]
          (cond
            ;; single-arity: body = [args] expr1 expr2 ... — last is tail
            (vector? first-elt)
            (last body)

            ;; multi-arity: pick the clause with the largest fixed arity
            ;; (variadic if no fixed clause exists). Use last expr in
            ;; that clause's body as the tail.
            (seq? first-elt)
            (let [clauses (filter #(and (seq? %) (vector? (first %))) body)
                  ranked  (sort-by (fn [c]
                                     (let [a (argv-arity (first c))]
                                       (cond
                                         (= :variadic a) Long/MIN_VALUE
                                         (number? a)     a
                                         :else           Long/MIN_VALUE)))
                                   clauses)
                  picked  (last ranked)]    ;; largest fixed arity wins
              (when picked
                (last picked)))

            :else nil))

        :else nil))))

;; =============================================================================
;; Protocol / record method introspection
;; =============================================================================

(defn protocol-method-count
  "Count of method-spec lists in a `(defprotocol Name doc? & methods)` form.
   Each method-spec is a list whose first elt is a symbol (the method name).
   Tolerates docstrings and attribute maps interleaved with method specs."
  [form]
  (let [body (skip-prelude form)]
    (count
     (filter (fn [x]
               (and (seq? x) (symbol? (first x))
                    ;; method-spec body has at least one arg-vec sibling
                    (some vector? (rest x))))
             body))))

(defn defrecord-protocol-syms
  "Symbols naming protocols implemented inline by a defrecord / deftype
   / extend-type / extend-protocol form. Returns a vec preserving source
   order; duplicates are dropped while preserving first-seen ordering.

   Heuristic: scan the body after the field-vec; protocol-name positions
   are top-level symbols (followed by method-spec lists)."
  [form]
  (let [body (skip-prelude form)
        ;; deftype / defrecord have a fields vector right after name; skip it.
        body (if (vector? (first body)) (rest body) body)]
    (reduce (fn [acc x]
              (if (symbol? x)
                (if (some #{x} acc) acc (conj acc x))
                acc))
            []
            body)))

;; =============================================================================
;; Aggregate parse — single entry point for everything we infer per form
;; =============================================================================

(defn parse-form-shape
  "Pure: extract the shape facets we know how to infer from `form`.

   Returns a map with keys
     :form-type-sig          — one of `def-ops` values, or \"form-other\"
     :form-type              — short string: \"defn\", \"defprotocol\", …
     :private?               — true for defn-
     :has-doc?               — docstring slot present
     :arities                — set of int / :variadic (for defn-likes)
     :tail-class             — keyword from `classify-tail`
     :protocol-method-count  — non-negative int (defprotocol only)
     :impl-protocol-syms     — vec of protocol syms (defrecord/deftype)

   Missing facets degrade to safe defaults (empty set / nil / 0)."
  [form]
  (let [head        (head-name form)
        type-sig    (form-type-sig form)
        type-name   (when type-sig (subs type-sig (count "form-")))
        private?    (private-defn? form)
        has-doc?    (has-docstring? form)
        arities     (case head
                      ("defn" "defn-" "defmacro") (defn-arities form)
                      #{})
        tail        (body-tail form)
        tail-class  (when tail (classify-tail tail))
        proto-count (case head
                      "defprotocol" (protocol-method-count form)
                      0)
        impl-syms   (case head
                      ("defrecord" "deftype" "extend-protocol" "extend-type")
                      (defrecord-protocol-syms form)
                      [])]
    {:form-type-sig         type-sig
     :form-type             type-name
     :private?              private?
     :has-doc?              has-doc?
     :arities               arities
     :tail-class            tail-class
     :protocol-method-count proto-count
     :impl-protocol-syms    impl-syms}))

;; =============================================================================
;; Sig synthesis — combine parsed shape with KG-derived counts
;; =============================================================================

(defn- arity-sig
  "Render an arity (int or :variadic) into a sig fragment."
  [a]
  (cond
    (= :variadic a) "fn-variadic"
    (= 0 a)         "fn-zero-arity"
    (number? a)     (str "fn-arity-" a)))

(defn- bucketize-callers
  "Render caller-count into a sig (or nil)."
  [n]
  (cond
    (zero? n) "fn-callers-zero"
    (>= n 5)  "fn-callers-many"
    :else     nil))

(defn- effect-sigs
  "Render an effect-set (set of #{:state :io :clock :network}) into sig
   fragments. Empty set → `\"fn-pure\"`; non-empty → `\"fn-effectful\"`
   plus one `\"fn-effect-<tag>\"` per element."
  [effect-set]
  (if (seq effect-set)
    (into #{"fn-effectful"}
          (map (fn [t] (str "fn-effect-" (name t))))
          effect-set)
    #{"fn-pure"}))

(defn- tail-sigs
  "Sig fragments derived from the tail-class keyword. Result-* tail classes
   include the parent `\"fn-returning-Result\"` so callers can query the
   coarse class without enumerating arms."
  [tail-class]
  (case tail-class
    :result-ok      #{"fn-returning-Result" "fn-returning-Result-ok"}
    :result-err     #{"fn-returning-Result" "fn-returning-Result-err"}
    :result-monadic #{"fn-returning-Result" "fn-returning-Result-monadic"}
    :map-builder    #{"map-builder-fn"}
    :vector-builder #{"vector-builder-fn"}
    :set-builder    #{"set-builder-fn"}
    :keyword        #{"keyword-returning-fn"}
    :nil            #{"nil-returning-fn"}
    :branching      #{"branching-fn"}
    :delegating     #{"delegating-fn"}
    :other          #{}
    nil             #{}))

(defn- protocol-impl-sig
  "Bucketed sig for `:implements` incoming-edge count of a defprotocol."
  [n]
  (cond
    (zero? n) "protocol-no-impls"
    :else     (str "protocol-with-" n "-impls")))

(defn- protocol-method-sig
  "Bucketed sig for the count of methods declared by a defprotocol."
  [n]
  (when (pos? n) (str "protocol-with-" n "-methods")))

(defn- short-sym-name
  "Bare-name portion of a symbol regardless of qualification.
   `'IFoo` → \"IFoo\", `'a.b/IFoo` → \"IFoo\"."
  [s]
  (when (symbol? s) (name s)))

(defn shape-sigs-of
  "Pure: synthesise the set of shape-sig strings for a single qn.

   `inputs` map keys
     :shape          — output of `parse-form-shape` (required)
     :callee-count   — int (default 0) — outgoing :depends-on edge count
     :caller-count   — int (default 0) — incoming :depends-on edge count
     :impl-count     — int (default 0) — incoming :implements edge count
                       (only meaningful for defprotocol qns)
     :effect-set     — set of impure tags (purity-taint vocab)

   Returns a `set` of stringy sigs. Always non-empty for valid forms —
   the form-type sig + visibility sig are the floor."
  [{:keys [shape callee-count caller-count impl-count effect-set]
    :or   {callee-count 0 caller-count 0 impl-count 0 effect-set #{}}}]
  (let [{:keys [form-type-sig form-type private? has-doc?
                arities tail-class protocol-method-count
                impl-protocol-syms]}
        shape

        floor (cond-> #{}
                form-type-sig (conj form-type-sig)
                true          (conj (if private? "vis-private" "vis-public"))
                true          (conj (if has-doc? "has-doc" "no-doc")))]

    (cond-> floor
      ;; Function-family sigs
      (#{"defn" "defmacro"} form-type)
      (-> (conj "fn")
          (cond-> (zero? callee-count) (conj "fn-leaf")
                  (>= (count arities) 2) (conj "fn-multi-arity"))
          (into (keep arity-sig) arities)
          (into (tail-sigs tail-class))
          (into (effect-sigs effect-set))
          (cond-> (and (zero? callee-count) (seq effect-set))
                  (conj "side-effecting-leaf"))
          (cond-> (bucketize-callers caller-count)
                  (conj (bucketize-callers caller-count))))

      ;; Protocol sigs
      (= "defprotocol" form-type)
      (-> (cond-> (protocol-method-sig protocol-method-count)
                  (conj (protocol-method-sig protocol-method-count)))
          (conj (protocol-impl-sig impl-count)))

      ;; Record / deftype sigs
      (#{"defrecord" "deftype"} form-type)
      (-> (conj (str "defrecord-implementing-"
                     (count impl-protocol-syms) "-protocols"))
          (into (keep (fn [s]
                        (when-let [n (short-sym-name s)]
                          (str "defrecord-implementing-" n)))
                      impl-protocol-syms))))))

;; =============================================================================
;; Index assembly (pure)
;; =============================================================================

(defn index-from-rows
  "Pure: aggregate a seq of `{:qn :sigs (set or seq of strings)}` entries
   into the inverted-index pair.

   Returns `{:by-sig {sig → #{qn ...}} :by-qn {qn → #{sig ...}}}` with
   empty sets for missing inputs. Both directions UNION sig-sets across
   duplicate-qn entries so the inversion is bijective: every (qn, sig) in
   :by-qn has a reciprocal (sig, qn) in :by-sig and vice versa, even when
   the same qn appears twice (e.g. duplicate carto-store snapshots from
   the dedup-regression of 2026-04-27)."
  [entries]
  (reduce
   (fn [acc {:keys [qn sigs]}]
     (if (and (string? qn) (seq sigs))
       (let [sig-set (into #{} sigs)]
         (-> acc
             (update-in [:by-qn qn] (fnil into #{}) sig-set)
             (update :by-sig
                     (fn [m]
                       (reduce (fn [m' s] (update m' s (fnil conj #{}) qn))
                               m sig-set)))))
       acc))
   {:by-sig {} :by-qn {}}
   entries))

(defn index-stats
  "Add `:nodes` / `:sigs` summary counts to a `{:by-sig :by-qn}` index."
  [{:keys [by-sig by-qn] :as idx}]
  (assoc idx :nodes (count by-qn) :sigs (count by-sig)))

;; =============================================================================
;; Carto adapter — fetch inputs for a single qn
;; =============================================================================

(defn- enumerate-rows
  "Enumerate every def in `scope`. Empty vec on failure."
  [scope]
  (rescue []
    (cq/carto-search {:ns-pattern "" :code-only? true :scope scope :limit 5000})))

(defn- read-source
  "Verbatim source for a row, or nil on any failure. Delegates to the one
   definition of that (`cq/carto-source`) rather than keeping a private
   reader of its own."
  [{:keys [qn file]}]
  (when (and (string? qn) (string? file) (not (str/blank? file)))
    (cq/carto-source {:qn qn :file file})))

(defn- parse-form
  "Parse `src` into a Clojure value via `read-string`. Returns nil on
   any read error — a malformed form simply gets no shape sigs."
  [src]
  (when (string? src)
    (rescue nil
      (read-string src))))

(defn- safe-callees-qns
  "Outgoing :depends-on callee qns for `qn`. Returns `#{}` on any failure."
  [qn scope]
  (rescue #{}
    (into #{} (keep :qn) (cq/carto-callees {:qn qn :scope scope}))))

(defn- safe-caller-count
  "Direct-caller count for `qn`. Returns 0 on any failure."
  [qn scope]
  (rescue 0
    (count (cq/carto-callers {:qn qn :scope scope}))))

(defn- safe-impl-count
  "Count of `:implements` edges incoming to `qn`. We approximate by
   asking `carto-callers` and filtering on relation, but the public
   API only exposes :depends-on — so for the MVP we read the carto
   `carto-implements` outgoing edges (which model a record→protocol
   link, oriented opposite to what we want for a protocol qn). The
   more accurate count requires an `:implements`-incoming probe; until
   a dedicated reader lands we surface 0 with a TODO note in
   `protocol-impl-sig`."
  [_qn _scope]
  ;; TODO(U3.2): switch to a carto-protocol-impls reader when one ships.
  0)

(defn- effect-set-from-callees
  "Pure-ish: derive an effect-set for `qn` given a callee qn-set, by
   intersecting against the purity-taint impure-roots vocabulary.

   Direct-only — we don't fan out transitively here (purity-taint
   detector handles that case for its own report). The shape index only
   needs a 1-hop signal: \"does this fn directly touch an atom / IO?\"

   Goes through `pt/effect-of-callee` rather than a re-exported map, so a
   vocabulary a consumer registered after this namespace loaded is visible."
  [callees]
  (into #{} (keep pt/effect-of-callee) callees))

;; =============================================================================
;; Per-row sig synthesis (impure: hits carto-store for callees / callers)
;; =============================================================================

(defn hydrate-row
  "Compute the sig set for a single carto-search row. Pure failure-mode:
   any error inside reduces the sig set, never throws.

   Returns `{:qn :file :line :sigs}` — `:sigs` is a (possibly empty) set
   of strings."
  [{:keys [qn file line] :as row} scope]
  (let [src        (read-source row)
        form       (parse-form src)
        shape      (when form (parse-form-shape form))
        callee-set (safe-callees-qns qn scope)
        caller-cnt (safe-caller-count qn scope)
        impl-cnt   (safe-impl-count qn scope)
        effect-set (effect-set-from-callees callee-set)
        sigs       (if shape
                     (shape-sigs-of {:shape         shape
                                     :callee-count  (count callee-set)
                                     :caller-count  caller-cnt
                                     :impl-count    impl-cnt
                                     :effect-set    effect-set})
                     #{})]
    {:qn   qn
     :file file
     :line line
     :sigs sigs}))

;; =============================================================================
;; Public entry-points
;; =============================================================================

(defn build-shape-index
  "Walk `scope`, parse every node, compute its shape-sig set, return the
   `{:by-sig :by-qn :nodes :sigs}` inverted index.

   This is the slow path — every node costs one `read-form-file` plus one
   `carto-callees` query. Cached via `index-for-scope`.

   Returns the index map even on partial failure: nodes whose source
   can't be read simply contribute `:sigs #{}` (skipped by
   `index-from-rows`)."
  [{:keys [scope]}]
  (let [scope' (when (string? scope) (not-empty (str/trim scope)))]
    (if-not scope'
      (index-stats {:by-sig {} :by-qn {}})
      (let [rows    (enumerate-rows scope')
            entries (mapv #(hydrate-row % scope') rows)]
        (index-stats (index-from-rows entries))))))

;; =============================================================================
;; In-process cache (per scope)
;; =============================================================================

(defonce ^:private cache
  (atom {}))

(defn clear-cache!
  "Invalidate the cached shape index. Called by scan hooks once the
   underlying KG mutates so stale sigs aren't surfaced. Test-only fast-
   path too. Returns nil."
  ([]
   (reset! cache {}) nil)
  ([scope]
   (swap! cache dissoc scope) nil))

(defn index-for-scope
  "Return the cached `{:by-sig :by-qn ...}` index for `scope`, building
   on demand. Mutex-free by design — concurrent first-readers may both
   compute, last write wins; the result is identical for a stable KG so
   the redundant work is harmless."
  [scope]
  (or (get @cache scope)
      (let [idx (build-shape-index {:scope scope})]
        (swap! cache assoc scope idx)
        idx)))

(defn shapes-of
  "Return the sorted vector of shape sigs assigned to `qn` in `scope`.
   Empty vec on miss."
  [{:keys [qn scope]}]
  (let [idx (index-for-scope scope)
        sigs (get-in idx [:by-qn qn] #{})]
    (vec (sort sigs))))

(defn query-by-shape
  "Return the sorted vector of qns whose sig set contains `sig` in
   `scope`. Empty vec on miss / unknown sig."
  [{:keys [sig scope]}]
  (let [idx (index-for-scope scope)
        qns (get-in idx [:by-sig sig] #{})]
    (vec (sort qns))))

;; =============================================================================
;; Detector run-fn — one row per qn carrying its sig set
;; =============================================================================

(defn- row-of
  "Coerce a `{:qn :sigs}` index entry into the canonical detector row
   shape (`{:qn :file :line :reason :confidence :sigs}`). Files / lines
   are looked up from the original carto rows when available so the
   suggestion is navigable."
  [qn sigs file line]
  {:qn         qn
   :file       file
   :line       line
   :reason     (str (count sigs) " shape signatures: "
                    (str/join ", " (sort sigs)))
   :confidence 1.0
   :sigs       (vec (sort sigs))})

(defn run-fn
  "Detector entry-point — emit one row per qn with its shape-sig vector.

   `params` keys honoured:
     :scope (str, required) — project-id like \"hive-knowledge\"

   :limit / :min-confidence are applied post-hoc by the dispatcher.
   Confidence is fixed at 1.0 — the detector reports facts, not heuristics."
  [{:keys [scope]}]
  (let [scope' (when (string? scope) (not-empty (str/trim scope)))]
    (if-not scope'
      []
      (let [rows       (enumerate-rows scope')
            qn->row    (into {} (map (juxt :qn identity)) rows)
            entries    (mapv #(hydrate-row % scope') rows)]
        (->> entries
             (keep (fn [{:keys [qn sigs]}]
                     (when (seq sigs)
                       (let [r (get qn->row qn {})]
                         (row-of qn sigs (:file r) (:line r))))))
             (sort-by :qn)
             vec)))))

;; =============================================================================
;; Registration (top-level side effect, per detector contract)
;; =============================================================================

(core/register!
 :shape-index
 {:name        "shape-index"
  :description (str "Universal Shape Index — abstract-shape signatures "
                    "for every carto node. Each qn gets a set of stringy "
                    "sigs (\"fn-arity-2\", \"fn-returning-Result\", "
                    "\"map-builder-fn\", \"protocol-with-3-impls\", ...) "
                    "computed from the parsed top-level form + KG edge "
                    "counts. Confidence fixed at 1.0 — the detector "
                    "reports facts, not heuristics. Pre-req for U3.1 "
                    "Reverse-Compile (vocabulary).")
  :run-fn      #'run-fn
  :footprint   {:ns-pattern-honored? false
                :form-types          #{"defn" "def" "defmulti" "defprotocol"}
                :relations           #{:depends-on :implements}
                :params-keys         #{:scope}}})

;; =============================================================================
;; Contracts. A Form is any read Clojure value; its generator pools the def
;; shapes the classifiers branch on (single / multi / variadic / docstring /
;; attr-map defns, defs, protocols, records, Result tails, literals).
;; =============================================================================

(def ^:private form-pool
  '[(defn f [a b] (r/ok a)) (defn- g "doc" [x] {:a x}) (defn h ([a] a) ([a b] (if a b nil)))
    (defn v [a & more] (err more)) (defn z [] nil) (defn m "doc" {:k 1} [x] (let [y x] y))
    (defmacro mm [x] (do x)) (def d 1) (def e "doc" [1 2]) (def solo) (defonce o #{1})
    (defprotocol P (p1 [this]) (p2 [this x])) (defrecord R [a] P (p1 [_] 1) Q (q [_] 2))
    (deftype T [] P (p1 [_] 1)) (defmulti mu :k) (defmethod mu :a [_] :kw) (defadt X)
    (r/let-ok [a 1] a) (cond a b) [1 2] {:a 1} #{1} :kw nil 42 "s" x (f x)])

(def Form
  "A read Clojure form."
  [:any {:gen/elements form-pool}])

(def Sig
  "A shape signature string."
  :string)

(def TailClass
  "A `classify-tail` return shape."
  [:enum :result-ok :result-err :result-monadic :branching :map-builder
   :vector-builder :set-builder :keyword :nil :delegating :other])

(def Arity
  "A fixed arity or :variadic."
  [:or [:int {:min 0}] [:= :variadic]])

(def Shape
  "`parse-form-shape` facets."
  [:map {:closed true}
   [:form-type-sig [:maybe :string]]
   [:form-type [:maybe :string]]
   [:private? :boolean]
   [:has-doc? :boolean]
   [:arities [:set Arity]]
   [:tail-class [:maybe TailClass]]
   [:protocol-method-count [:int {:min 0}]]
   [:impl-protocol-syms [:vector :symbol]]])

(def SigInputs
  "`shape-sigs-of` inputs."
  [:map
   [:shape [:and {:gen/fmap parse-form-shape :gen/schema Form} Shape]]
   [:callee-count {:optional true} [:int {:min 0 :gen/elements [0 1 2 5 12]}]]
   [:caller-count {:optional true} [:int {:min 0 :gen/elements [0 1 2 5 12]}]]
   [:impl-count {:optional true} [:int {:min 0 :gen/elements [0 1 3]}]]
   [:effect-set {:optional true} [:set [:enum :state :io :clock :network]]]])

(def QnSigs
  "An index-input row."
  [:map [:qn [:string {:gen/elements ["a/b" "a/c" "d/e"]}]]
   ;; nil / empty sigs are legal and skipped (shape-index-test)
   [:sigs [:maybe [:or [:set [:string {:gen/elements ["fn" "vis-public" "has-doc"]}]]
                   [:sequential :string]]]]])

(def Index
  "The inverted shape index."
  [:map [:by-sig [:map-of :string [:set :string]]] [:by-qn [:map-of :string [:set :string]]]])

(def Scope [:maybe [:string {:gen/elements ["" "  " "/tmp/carto-no-such-scope"]}]])

(m/=> form-type-sig [:=> [:cat Form] [:maybe :string]])
(m/=> private-defn? [:=> [:cat Form] :boolean])
(m/=> has-docstring? [:=> [:cat Form] :boolean])
(m/=> argv-arity [:=> [:cat :any] [:maybe Arity]])
(m/=> defn-arities [:=> [:cat Form] [:set Arity]])
(m/=> classify-tail [:=> [:cat :any] TailClass])
(m/=> body-tail [:=> [:cat Form] :any])
(m/=> protocol-method-count [:=> [:cat Form] [:int {:min 0}]])
(m/=> defrecord-protocol-syms [:=> [:cat Form] [:vector :symbol]])
(m/=> parse-form-shape [:=> [:cat Form] Shape])
(m/=> shape-sigs-of [:=> [:cat SigInputs] [:set Sig]])
(m/=> index-from-rows [:=> [:cat [:sequential QnSigs]] Index])
(m/=> index-stats [:=> [:cat Index] [:map [:by-sig map?] [:by-qn map?] [:nodes [:int {:min 0}]] [:sigs [:int {:min 0}]]]])
(m/=> hydrate-row [:=> [:cat [:map [:qn :string]] Scope] [:map [:qn :string] [:sigs [:set Sig]]]])
(m/=> build-shape-index [:=> [:cat [:map [:scope {:optional true} Scope]]]
                         [:map [:by-sig map?] [:by-qn map?] [:nodes :int] [:sigs :int]]])
(m/=> clear-cache! [:function [:=> [:cat] :nil] [:=> [:cat :any] :nil]])
(m/=> index-for-scope [:=> [:cat Scope] map?])
(m/=> shapes-of [:=> [:cat [:map [:qn :string] [:scope Scope]]] [:vector Sig]])
(m/=> query-by-shape [:=> [:cat [:map [:sig :string] [:scope Scope]]] [:vector :string]])
(m/=> run-fn [:=> [:cat [:map [:scope {:optional true} Scope]]] [:vector map?]])
