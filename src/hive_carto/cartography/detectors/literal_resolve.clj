;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.detectors.literal-resolve
  "Literal-resolve detector — flag call-sites of dynamic-resolution
   helpers (`requiring-resolve` / `resolve` / `find-var` / `eval`).

   Two outcomes per call-site:

   - **Literal quoted-symbol arg** (`(requiring-resolve 'foo.bar/baz)`)
     → high-confidence projected edge. The target qn is statically
     known, so KG / carto consumers can treat it as a normal
     :depends-on edge. Confidence 0.95, `:verified true`,
     `:target-qn \"foo.bar/baz\"`.

   - **Dynamic arg** (`(requiring-resolve (symbol s))`)
     → an :unverifiable barrier. The KG cannot project an edge here
     because the target is computed at runtime. Confidence 0.6,
     `:verified false`, `:target-qn` absent.

   The detector emits **data only** — it never writes to the KG. The
   dispatcher (`detectors/run-detector`) consumes the rows; downstream
   consumers (carto edge synthesis, scan provenance) decide what to
   do with the projection / barrier.

   Algorithm
   ---------
   1. Enumerate defs in `:scope` via `cq/carto-search` (covers the
      vectordb-indexed surface). Distinct files are extracted.
   2. For each unique file, slurp source from disk, parse with
      `rewrite-clj.parser/parse-string-all`, and walk top-level
      forms.
   3. For each top-level form, resolve the anchor qn:
        - def-style form (`defn`/`def`/`defmacro`/...)
          → `<ns>/<def-name>`
        - other top-level form → `<ns>` (file-level qn).
   4. Walk every nested `:list` node looking for an op token whose
      sexpr matches one of the four target fns (plain or
      `clojure.core/`-qualified). Inspect the first arg shape:
        - `:quote` node wrapping a `:token` symbol → literal.
        - `(quote sym)` list → literal.
        - anything else → dynamic.
   5. Emit a canonical detector row anchored to the enclosing-form
      qn with the `:line` of the call-site itself.

   Output shape (per `core/register!` contract)
     {:qn :file :line :reason :confidence :verified [:target-qn]}

   Reads files directly from disk (no KG writes, no Milvus mutation).
   Source enumeration is best-effort — `cq/carto-search` failures
   degrade to an empty result vec rather than throwing."
  (:require [clojure.string :as str]
            [hive-carto.carto-editing.queries :as cq]
            [hive-carto.cartography.detectors.core :as core]
            [rewrite-clj.node :as n]
            [rewrite-clj.parser :as parser]
            [hive-dsl.result :refer [rescue]]))

;; =============================================================================
;; Constants
;; =============================================================================

(def ^:private target-fn-syms
  "Symbols treated as dynamic-resolution call sites. Plain and
   `clojure.core/`-qualified spellings both match (sexpr-equivalent)."
  #{'requiring-resolve 'resolve 'find-var 'eval
    'clojure.core/requiring-resolve
    'clojure.core/resolve
    'clojure.core/find-var
    'clojure.core/eval})

(def ^:private confidence-literal 0.95)
(def ^:private confidence-dynamic 0.6)

;; =============================================================================
;; AST helpers (rewrite-clj)
;; =============================================================================

(defn- safe-sexpr
  "Coerce a node to its sexpr representation, returning ::unparseable
   on failure so downstream `contains?` / `=` checks short-circuit
   cleanly without exception fan-out."
  [node]
  (rescue :?_current-ns_?/unparseable
    (n/sexpr node)))

(defn- noise-tag?
  "Tags that carry no semantic content for our walk: whitespace,
   newlines, commas, comments, and #_ uneval markers."
  [t]
  (or (= t :whitespace)
      (= t :newline)
      (= t :comma)
      (= t :comment)
      (= t :uneval)))

(defn- significant-children
  "Drop noise children — keep only token + container nodes. Returns
   nil for non-inner nodes."
  [node]
  (when (n/inner? node)
    (->> (n/children node)
         (remove (fn [c] (noise-tag? (n/tag c)))))))

(defn- token-sym
  "If `node` is a :token whose sexpr is a symbol, return that symbol;
   else nil."
  [node]
  (when (and node (= :token (n/tag node)))
    (let [s (safe-sexpr node)]
      (when (symbol? s) s))))

(defn- unwrap-meta
  "Unwrap `^meta` / `#^meta` nodes down to the value node they tag,
   recursively. Returns `node` unchanged when it is not a metadata
   node."
  [node]
  (loop [n node]
    (if (and n (#{:meta :meta*} (n/tag n)))
      (recur (last (significant-children n)))
      n)))

(defn- list-head-sym
  "Symbol at the head of a list-shaped node, or nil if the head is
   not a plain token symbol."
  [node]
  (when (= :list (n/tag node))
    (token-sym (first (significant-children node)))))

;; =============================================================================
;; Top-level form classification
;; =============================================================================

(defn- def-form?
  "True when the head symbol of a list-form starts with `def`
   (covers def, defn, defmacro, defmulti, defmethod, defprotocol,
   defrecord, deftype, deftest, defonce, ...)."
  [node]
  (when-let [head (list-head-sym node)]
    (str/starts-with? (name head) "def")))

(defn- ns-form?
  [node]
  (= 'ns (list-head-sym node)))

(defn- def-name-of
  "Return the def-form's name slot as a string, or nil. Skips leading
   metadata-tagged nodes so `(defn ^:private foo ...)` resolves to
   `foo`."
  [node]
  (let [rest-children (rest (significant-children node))]
    (some (fn [c]
            (when-let [s (token-sym (unwrap-meta c))]
              (name s)))
          rest-children)))

(defn- ns-name-of
  "Find the first top-level `(ns name ...)` form under `root` and
   return `name` as a string. Falls back to nil when missing or
   unparseable."
  [root]
  (some (fn [child]
          (when (ns-form? child)
            (def-name-of child)))
        (n/children root)))

;; =============================================================================
;; Call-site detection
;; =============================================================================

(defn- target-call
  "When `node` is `(<target-fn> <arg> ...)`, return
   `{:fn op-sym :arg arg-node :line int}`. Otherwise nil."
  [node]
  (when (= :list (n/tag node))
    (when-let [op-sym (list-head-sym node)]
      (when (contains? target-fn-syms op-sym)
        (let [children (significant-children node)
              arg      (second children)
              m        (rescue nil
                         (meta node))
              line     (or (:row m)
                           (when-let [op (first children)]
                             (:row (rescue nil
                                     (meta op)))))]
          {:fn op-sym :arg arg :line line})))))

(defn- literal-target
  "If `arg-node` is a quoted-symbol literal, return its fully-spelled
   name as a string; else nil. Recognises both rewrite-clj `:quote`
   nodes (`'foo/bar`) and explicit `(quote foo/bar)` lists.

   Quoted *non-symbol* forms (e.g. `'(do)`) are NOT literal symbol
   targets — those fall through to the dynamic branch."
  [arg-node]
  (cond
    (nil? arg-node) nil

    (= :quote (n/tag arg-node))
    (when-let [sym (token-sym (first (significant-children arg-node)))]
      (str sym))

    (= :list (n/tag arg-node))
    (when (= 'quote (list-head-sym arg-node))
      (let [children (significant-children arg-node)]
        (when-let [sym (token-sym (second children))]
          (str sym))))

    :else nil))

(defn- short-fn-name
  "Strip any `clojure.core/` prefix off `op-sym` for human-readable
   reasons."
  [op-sym]
  (let [s (str op-sym)]
    (if-let [i (str/last-index-of s "/")]
      (subs s (inc i))
      s)))

(defn- walk-call-sites
  "Walk every list node under `root-node` (inclusive) and return a
   vector of call-site descriptors `{:fn :arg :line}`."
  [root-node]
  (->> (tree-seq n/inner? n/children root-node)
       (keep target-call)
       vec))

;; =============================================================================
;; Row construction
;; =============================================================================

(defn- call-site->row
  "Project one `{:fn :arg :line}` descriptor into a canonical detector
   row anchored at `qn` with `file`.

   `:call-fn` names WHICH of the target fns the site invokes — the fact a
   rewrite needs, and the one the reason string otherwise only prose-encodes."
  [{:keys [fn arg line]} qn file]
  (let [fn-short (short-fn-name fn)]
    (if-let [target (literal-target arg)]
      {:qn         qn
       :file       file
       :line       line
       :reason     (str fn-short " literal target -> " target)
       :confidence confidence-literal
       :call-fn    fn-short
       :target-qn  target
       :verified   true}
      {:qn         qn
       :file       file
       :line       line
       :reason     (str fn-short " dynamic arg - unverifiable")
       :confidence confidence-dynamic
       :call-fn    fn-short
       :verified   false})))

(defn- candidates-for-form
  "Yield rows for one top-level `top-node` anchored at `default-qn`."
  [top-node default-qn file]
  (mapv #(call-site->row % default-qn file)
        (walk-call-sites top-node)))

(defn- form-anchor-qn
  "Resolve the qn anchor for a top-level form. Defs anchor to
   `<ns>/<name>`; everything else anchors to `<ns>` (file-level)."
  [top-node ns-str]
  (if (def-form? top-node)
    (str ns-str "/" (or (def-name-of top-node) "anonymous"))
    ns-str))

;; =============================================================================
;; Public scan entry-point (pure)
;; =============================================================================

(defn scan-content
  "Pure: parse `content` (full file source) and emit detector rows for
   every literal-resolve / dynamic-resolve call site contained therein.
   `:file` is propagated into the rows. `:default-ns` is used when the
   `(ns ...)` form is missing or unparseable.

   Returns `[]` on parse failure rather than throwing — callers treat
   this as 'no candidates' and continue."
  [content {:keys [file default-ns]}]
  (rescue []
    (let [root   (parser/parse-string-all content)
              ns-str (or (ns-name-of root) default-ns "unknown-ns")
              tops   (->> (n/children root)
                          (filter #(= :list (n/tag %))))]
          (vec
           (mapcat
            (fn [top]
              (candidates-for-form top (form-anchor-qn top ns-str) file))
            tops)))))

;; =============================================================================
;; Scope enumeration
;; =============================================================================

(defn- scope-files
  "Resolve the unique source files that belong to `scope` via
   `cq/carto-search`. Returns a vector of distinct file-path strings.
   Carto / Milvus failures degrade to `[]`."
  [scope]
  (rescue []
    (->> (cq/carto-search {:ns-pattern "" :code-only? true
                               :scope      scope
                               :limit      5000})
             (keep :file)
             (distinct)
             (filter string?)
             vec)))

(defn- safe-slurp
  "Best-effort `slurp` — returns nil on any IO failure rather than
   propagating. Detector must not crash on a missing file."
  [path]
  (rescue nil
    (slurp path)))

;; =============================================================================
;; run-fn
;; =============================================================================

(defn run-fn
  "Detector entry-point. See ns docstring for algorithm + scoring.

   `params` keys honored:
     :scope (str, required) — project-id like \"hive-knowledge\".

   Filtering by `:limit` / `:min-confidence` is applied by the
   dispatcher post-hoc; this run-fn only uses `:scope` to enumerate."
  [{:keys [scope]}]
  (let [scope' (when (string? scope) (not-empty (str/trim scope)))]
    (if-not scope'
      []
      (let [files (scope-files scope')]
        (vec
         (mapcat
          (fn [file]
            (when-let [content (safe-slurp file)]
              (scan-content content {:file file})))
          files))))))

;; =============================================================================
;; Registration (top-level side effect, per detector contract)
;; =============================================================================

(core/register!
 :literal-resolve
 {:name        "literal-resolve"
  :description (str "Flag call-sites of requiring-resolve / resolve / find-var / eval. "
                    "Literal quoted-symbol arg -> projected edge "
                    "(confidence 0.95, verified true, target-qn known). "
                    "Dynamic arg -> :unverifiable barrier "
                    "(confidence 0.6, verified false). Emits data only; no KG writes.")
  :run-fn      #'run-fn
  :footprint   {:ns-pattern-honored? false
                :form-types          #{"defn" "def" "defmacro"}
                :relations           #{:depends-on}
                :params-keys         #{:scope}}})
