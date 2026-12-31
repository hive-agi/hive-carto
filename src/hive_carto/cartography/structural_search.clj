;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.structural-search
  "AST-aware structural code search.

   Replaces naive regex queries like `grep \"try.*catch Exception _.*nil\"`
   with pattern matching on parsed Clojure forms via rewrite-clj zippers.

   Patterns are plain Clojure data:
   - `'?sym`      — wildcard that captures the matched subform (by symbol name)
   - `'_`         — wildcard that matches anything, no capture
   - lists        — recursively match element-wise (fixed length)
   - maps         — match entry-wise, irrespective of order
   - `(?reader-fn …)` and the other `pattern-source/reader-forms` — match
     only that reader syntax (`#(…)`, `'x`, `@x`, …); `pattern-source` reads
     them from source text and renders them back
   - everything else — exact equality on the form's sexpr

   The matcher is pure (no IO) and runs against rewrite-clj zlocs.
   `search-file` / `search-files` layer file IO on top, with per-file
   failure isolation via `hive-dsl.result/rescue`."
  (:require [clojure.string :as str]
            [hive-dsl.result :as r]
            [hive-shape.fs.source-exts :as sx]
            [hive-system.fs.core :as fs]
            [rewrite-clj.zip :as z]
            [hive-carto.cartography.pattern-source :as ps]))

;; =============================================================================
;; Pattern primitives
;; =============================================================================

(defn- capture-sym?
  "True if pattern element is a ?foo wildcard (captures the matched form)."
  [x]
  (and (symbol? x)
       (let [s (name x)]
         (and (> (count s) 1)
              (= \? (first s))))))

(defn- blank-wildcard?
  "True if pattern element is `_` — match anything, no capture."
  [x]
  (and (symbol? x) (= '_ x)))

(def matcher-preds
  "Named predicates `(?pred name)` may use. CLOSED on purpose: a pattern
   arrives as EDN source text over the MCP wire, and resolving an arbitrary
   symbol at match time would let it name any var in the image."
  {'symbol?  symbol?
   'keyword? keyword?
   'string?  string?
   'number?  number?
   'map?     map?
   'vector?  vector?
   'set?     set?
   'seq?     seq?})

(defn- matcher-form?
  "True for `(?re \"…\")` / `(?pred name)` — a pattern element that TESTS the
   form instead of equalling it.

   Spelled as a LIST headed by a reserved `?` symbol, not as `[:re \"…\"]`.
   The pattern language already reserves `?`-prefixed symbols, so `(?re …)` is
   unambiguous — it is not readable as real Clojure source, so it can never
   collide with a form someone wants to match. `[:re \"…\"]` would: that is a
   malli regex schema, and a vector pattern already matches a vector
   element-wise, so the data spelling would make malli schemas unmatchable."
  [x]
  (and (seq? x)
       (seq x)
       (contains? '#{?re ?pred} (first x))))

(defn- contains-form?
  "True for `(?contains template)` — matches when the form itself or any form
   nested inside it matches `template`."
  [x]
  (and (seq? x)
       (= '?contains (first x))
       (= 2 (count x))))

(def ^:private reader-sugar
  "Plain-data heads the Clojure reader produces FROM reader syntax, keyed to
   that syntax's node tag: `'x` reads as `(quote x)`, `@x` as
   `(clojure.core/deref x)`, `#'x` as `(var x)`."
  {'quote              :quote
   'deref              :deref
   'clojure.core/deref :deref
   'var                :var})

(defn capture-name
  "Strip the leading `?` from a capture symbol, returning the bare keyword name.
   (capture-name '?body) => :body
   (capture-name '?&rest) => :rest"
  [sym]
  (let [s (subs (name sym) 1)]
    (keyword (if (and (> (count s) 1) (= \& (first s)))
               (subs s 1)
               s))))

(defn- rest-capture?
  "True if pattern element is a ?&foo rest-wildcard — captures all remaining
   elements as a string. Must appear as the last element in a list/vector pattern."
  [x]
  (and (symbol? x)
       (let [s (name x)]
         (and (> (count s) 2)
              (= "?&" (subs s 0 2))))))

(defn- blank-segment?
  "True if pattern element is `_&` — matches zero or more consecutive forms
   without capturing them."
  [x]
  (and (symbol? x) (= '_& x)))

(defn- segment?
  "True if pattern element consumes a SPAN of children rather than exactly one:
   a `?&name` rest-capture or a `_&` blank segment."
  [x]
  (or (rest-capture? x) (blank-segment? x)))

(defn- safe-sexpr
  "Read a zloc as an sexpr, returning ::unreadable on failure.
   rewrite-clj can hold nodes (e.g. reader-conditionals) that sexpr can't handle."
  [zloc]
  (r/rescue ::unreadable (z/sexpr zloc)))

(defn- zloc-children
  "Seq of child zlocs of a list/vector/map/set zloc, skipping whitespace.
   Returns nil if zloc has no children."
  [zloc]
  (when-let [first-child (z/down zloc)]
    (->> (iterate z/right first-child)
         (take-while some?))))

;; =============================================================================
;; Pattern matching core
;; =============================================================================

(declare match-pattern)

(defn- match-seq
  "Match a seq of pattern elements against a seq of child zlocs, honouring
   SEGMENT elements (`?&name`, `_&`) that consume zero or more children and may
   sit anywhere in the pattern, not only at the tail.

   Segments match LAZILY: the shortest span that still lets the remainder of the
   pattern match wins, so an anchored tail like `(try ?&body (catch ?c ?e nil))`
   binds :body to everything up to the FIRST matching catch clause.

   `opts` is threaded to every nested `match-pattern` call.

   Returns {:bindings ...} or nil. Later elements win on binding-name collision,
   the same rule the positional path applies."
  [pats children opts]
  (cond
    (empty? pats)
    (when (empty? children) {:bindings {}})

    (segment? (first pats))
    (let [seg (first pats)
          rst (rest pats)
          cs  (vec children)]
      (loop [n 0]
        (when (<= n (count cs))
          (if-let [sub (match-seq rst (subvec cs n) opts)]
            (if (rest-capture? seg)
              (update sub :bindings
                      #(merge {(capture-name seg)
                               (str/join " " (map z/string (subvec cs 0 n)))}
                              %))
              sub)
            (recur (inc n))))))

    :else
    (when-let [child (first children)]
      (when-let [this (match-pattern (first pats) child opts)]
        (when-let [sub (match-seq (rest pats) (rest children) opts)]
          (update sub :bindings #(merge (:bindings this) %)))))))

(defn- match-list
  "Match a seq pattern against a container zloc (list/vector).

   A pattern element is either a SINGLE-form element (literal, `_`, `?capture`,
   or a nested pattern) or a SEGMENT — `?&name`, which captures the span as one
   space-joined string, or `_&`, which consumes it without capturing. A segment
   matches zero or more consecutive children and may appear anywhere in the
   pattern.

   Segment-free patterns must match the container's length exactly; that path
   stays flat and allocation-free, since it runs on every descendant of every
   form of every file scanned.

   `opts` is threaded to every nested `match-pattern` call.

   Merges bindings from child matches, later elements winning on collision.
   Returns {:bindings ...} or nil."
  [pattern zloc opts]
  (let [children (vec (zloc-children zloc))
        pattern  (vec pattern)]
    (if (some segment? pattern)
      (match-seq pattern children opts)
      (when (= (count pattern) (count children))
        (reduce (fn [acc [pat child]]
                  (if-let [sub (match-pattern pat child opts)]
                    (update acc :bindings merge (:bindings sub))
                    (reduced nil)))
                {:bindings {}}
                (map vector pattern children))))))

(defn- match-matcher
  "Apply a `(?re \"…\")` / `(?pred name)` element to `zloc`. Pure.

   Tests the form's VALUE as a string — a symbol matches its name, a string
   its content, a keyword its `:kw` printing — so `(?re \"^hive-mcp\\\\.\")`
   matches the symbol `hive-mcp.tools.cli` inside a require vector, which is
   the shape every prefix house rule needs.

   An optional trailing capture symbol binds what matched:
   `(?re \"^hive-mcp\\\\.\" ?host)` reports WHICH namespace tripped the rule,
   which is the difference between a finding and an actionable one.

   An unreadable form never matches, and an unknown predicate name never
   matches — a rule naming a predicate that does not exist must find nothing
   rather than throw at every call site."
  [[head arg capture] zloc]
  (let [s (safe-sexpr zloc)]
    (when-not (= ::unreadable s)
      (let [ok? (case head
                  ?re   (and (string? arg)
                             (some? (re-find (re-pattern arg) (str s))))
                  ?pred (when-let [p (get matcher-preds arg)] (p s))
                  false)]
        (when ok?
          {:bindings (if (capture-sym? capture)
                       {(capture-name capture) (z/string zloc)}
                       {})})))))

(defn- match-contains
  "Apply `(?contains template)` to `zloc`: bindings of the first form, in
   depth-first order starting at `zloc` itself, that matches `template`."
  [[_ template] zloc opts]
  (->> (iterate z/next (z/subzip zloc))
       (take-while #(and % (not (z/end? %))))
       (some #(match-pattern template % opts))))

(defn- seq-container-tags
  "The zloc tags an ordinary SEQ pattern may match. Lenient (the default)
   admits list, vector and `#()` containers. `:strict-containers? true` admits
   only a list, plus a `#()` form when the pattern head is `fn*`; any other
   `#()` is reached only through an explicit `(?reader-fn …)` element."
  [pattern {:keys [strict-containers?]}]
  (if strict-containers?
    (if (= 'fn* (first pattern)) #{:list :fn} #{:list})
    #{:list :vector :fn}))

(defn- map-entry-locs
  "The `[key-loc val-loc]` entries of a map zloc, skipping `#_` discarded
   children, or nil when `zloc` is not a map or its live children do not pair
   up. A namespaced map (`#:a{:b 1}`) answers its inner map's entries, whose
   keys rewrite-clj reads qualified (`:a/b`); that inner map answers nil on
   its own, so a namespaced map is matched once, at the namespaced-map node."
  [zloc]
  (let [map-loc (case (z/tag zloc)
                  :map            (when-not (= :namespaced-map (some-> zloc z/up z/tag))
                                    zloc)
                  :namespaced-map (some-> zloc z/down z/right)
                  nil)
        live    (when (= :map (some-> map-loc z/tag))
                  (vec (remove #(= :uneval (z/tag %)) (zloc-children map-loc))))]
    (when (and live (even? (count live)))
      (mapv vec (partition 2 live)))))

(defn- merge-bindings
  "Merge capture bindings `b` into `a`, or nil when one capture name would
   bind two different texts."
  [a b]
  (reduce-kv (fn [acc k v]
               (let [held (get acc k ::unbound)]
                 (cond
                   (= ::unbound held) (assoc acc k v)
                   (= held v)         acc
                   :else              (reduced nil))))
             a
             b))

(defn- match-entries
  "Pair every pattern entry with a distinct source entry, backtracking over
   `candidates`. Returns {:bindings …} or nil."
  [pattern-entries candidates bindings opts]
  (if-let [[pk pv] (first pattern-entries)]
    (some (fn [i]
            (let [[key-loc val-loc] (nth candidates i)]
              (when-let [km (match-pattern pk key-loc opts)]
                (when-let [vm (match-pattern pv val-loc opts)]
                  (when-let [merged (some-> bindings
                                            (merge-bindings (:bindings km))
                                            (merge-bindings (:bindings vm)))]
                    (match-entries (rest pattern-entries)
                                   (into (subvec candidates 0 i) (subvec candidates (inc i)))
                                   merged
                                   opts))))))
          (range (count candidates)))
    {:bindings bindings}))

(defn- match-map
  "Match a map pattern against a map or namespaced-map zloc entry-wise,
   irrespective of order: the entry counts must be equal, captures bind in key
   or value position, and a capture bound twice must bind the same text. An
   odd live child count never matches."
  [pattern zloc opts]
  (when-let [entries (map-entry-locs zloc)]
    (when (= (count pattern) (count entries))
      (match-entries (seq pattern) entries {} opts))))

(defn- match-reader-form
  "Apply a `(?reader-… …)` element (`pattern-source/reader-forms`) to `zloc`:
   only the node of that reader syntax matches, its children element-wise
   against the arguments. `(?reader-meta m x)` also matches the legacy `#^m x`;
   `(?reader-regex \"src\")` compares the regex source text."
  [[head & args] zloc opts]
  (let [tag (z/tag zloc)]
    (case head
      ?reader-regex (when (and (= :regex tag) (= (first args) (:pattern (z/node zloc))))
                      {:bindings {}})
      ?reader-meta  (when (contains? #{:meta :meta*} tag)
                      (match-list args zloc opts))
      (when (= (get ps/reader-forms head) tag)
        (match-list args zloc opts)))))

(defn match-pattern
  "Walk a rewrite-clj zloc checking if its shape matches a pattern.

   Pattern is a Clojure data structure where:
   - symbols prefixed ? are wildcards that capture the matched subform
   - _ matches anything without capture
   - `?&name` matches a SEGMENT — zero or more consecutive forms — and captures
     it as one space-joined string; `_&` does the same without capturing.
     A segment may appear anywhere in a list/vector pattern, and matches lazily
     (shortest span that lets the rest of the pattern match)
   - `(?re \"regex\")` TESTS the form's value as a string instead of equalling
     it — `(?re \"^hive-mcp\\\\.\")` matches the symbol `hive-mcp.tools.cli`.
     `(?pred symbol?)` tests a named predicate from `matcher-preds`. Either
     takes an optional trailing capture symbol that binds what matched:
     `(?re \"^hive-mcp\\\\.\" ?host)`
   - `(?contains template)` matches a form when it, or any form nested at any
     depth inside it, matches `template`; bindings come from the first such
     form in depth-first order.
   - a reader form (`pattern-source/reader-forms`) matches only the node of
     that reader syntax: `(?reader-fn inc %)` matches `#(inc %)`, never the
     list `(inc %)`; `(?reader-quote up)` matches `'up`.
   - `(quote x)`, `(deref x)` / `(clojure.core/deref x)` and `(var x)` match
     the reader node (`'x`, `@x`, `#'x`) as well as the explicit list.
   - lists / seqs match containers (list or vector zloc) element-wise; without
     a segment the lengths must be equal
   - vectors match a vector zloc element-wise
   - maps match a map or namespaced-map zloc entry-wise, irrespective of order
     (`match-map`)
   - all other values require exact equality on (z/sexpr zloc)

   `opts` (3-arity):
   - `:strict-containers? true` — a seq pattern matches only a LIST zloc (and a
     `#()` zloc when its head is `fn*`), never a vector and never another
     `#()`. Applies at every depth.

   Returns {:bindings {kw form-str}} on match, nil on mismatch.

   Example pattern: (list 'try '?&body (list 'catch 'Exception '_ 'nil))
   Matches any `(try X... (catch Exception _ nil))` whatever the body length,
   and captures the body forms as :body."
  ([pattern zloc]
   (match-pattern pattern zloc nil))
  ([pattern zloc opts]
   ;; NOTE: `nil` is a valid literal pattern (matches `nil` in source), so we
   ;; cannot short-circuit on `(nil? pattern)`. Only bail when the zloc is
   ;; missing — a nil zloc can never match anything.
   (when zloc
     (cond
       ;; Blank wildcard — match anything, no capture.
       (blank-wildcard? pattern)
       {:bindings {}}

       ;; Capture wildcard — match anything, bind by name.
       (capture-sym? pattern)
       {:bindings {(capture-name pattern) (z/string zloc)}}

       ;; Descendant element — search the subtree rooted at zloc.
       (contains-form? pattern)
       (match-contains pattern zloc opts)

       ;; Matcher element — TEST the form rather than equal it. Checked before
       ;; the seq branch: `(?re "…")` is a list, and would otherwise be matched
       ;; element-wise against a two-element container.
       (matcher-form? pattern)
       (match-matcher pattern zloc)

       ;; Reader form — only the node of that reader syntax, never a list.
       (ps/reader-form? pattern)
       (match-reader-form pattern zloc opts)

       ;; (quote x) / (deref x) / (var x) against the reader node; any other
       ;; zloc falls through to the seq branch below.
       (and (seq? pattern)
            (= (get reader-sugar (first pattern) ::none) (z/tag zloc)))
       (match-list (rest pattern) zloc opts)

       ;; Seq pattern — must match a container element-wise.
       (seq? pattern)
       (when (contains? (seq-container-tags pattern opts) (z/tag zloc))
         (match-list pattern zloc opts))

       ;; Vector pattern — match a vector zloc element-wise.
       (vector? pattern)
       (when (= :vector (z/tag zloc))
         (match-list pattern zloc opts))

       ;; Map pattern — entry-wise, irrespective of order.
       (map? pattern)
       (match-map pattern zloc opts)

       ;; Scalar literal — exact equality on the zloc's sexpr.
       :else
       (let [s (safe-sexpr zloc)]
         (when (and (not= ::unreadable s) (= pattern s))
           {:bindings {}}))))))

;; =============================================================================
;; Pattern introspection — static hints for zero-match debugging
;; =============================================================================

(defn- pattern-head-sym
  "Return the literal head symbol of a seq pattern if present, else nil.
   Wildcards don't count — they would shadow arity reasoning."
  [pattern]
  (when (and (seq? pattern) (seq pattern))
    (let [h (first pattern)]
      (when (and (symbol? h)
                 (not (capture-sym? h))
                 (not (blank-wildcard? h)))
        h))))

(defn explain-pattern
  "Return a short human-readable hint explaining the shape a pattern will match.

   Intended as a zero-match diagnostic: the positional matcher is silent on
   mismatch, so a caller that gets count=0 benefits from seeing the arity / head
   / shape the pattern actually requires — and, when the pattern is positional,
   the segment wildcard that would widen it.

   Handles all pattern categories recognised by `match-pattern`:
   - blank wildcard `_`        → matches any single form, no capture
   - capture wildcard `?x`     → matches any single form, binds by name
   - segment `?&xs` / `_&`     → matches zero or more consecutive forms
   - seq / list pattern         → container match; surfaces head + arity
   - reader form `(?reader-fn …)` → matches only that reader syntax
   - vector pattern             → vector match
   - scalar (anything else)     → exact equality on the form's sexpr

   Pure; no IO. Safe to call with any EDN-readable pattern."
  [pattern]
  (cond
    (nil? pattern)
    "Pattern is nil — no shape to match."

    (blank-wildcard? pattern)
    "Pattern is blank wildcard `_` — matches any single form."

    (blank-segment? pattern)
    "Pattern is blank segment `_&` — matches zero or more consecutive forms, no capture."

    (rest-capture? pattern)
    (str "Pattern is segment wildcard `" pattern "` — matches zero or more consecutive forms, binds as :"
         (name (capture-name pattern)) ".")

    (capture-sym? pattern)
    (str "Pattern is capture wildcard `" pattern "` — matches any single form, binds as :"
         (name (capture-name pattern)) ".")

    (contains-form? pattern)
    (str "Pattern is a descendant element `(?contains ...)` — matches a form when it,"
         " or any form nested inside it, matches: " (explain-pattern (second pattern)))

    (ps/reader-form? pattern)
    (str "Pattern is reader syntax `" (ps/emit-source-pattern pattern)
         "` — matches only that reader node, never an ordinary list or vector.")

    (seq? pattern)
    (let [n        (count pattern)
          head     (pattern-head-sym pattern)
          segs     (count (filter segment? pattern))
          arity    (dec n)
          min-args (dec (- n segs))]
      (cond
        (zero? n)
        "Pattern is an empty list — cannot match any form."

        (and head (pos? segs))
        (str "Expected a `(" head " ...)` form with at least " min-args
             " args after head; " segs " segment wildcard(s) absorb any number of"
             " further forms. Segments match lazily — the shortest span that lets"
             " the rest of the pattern match wins.")

        head
        (str "Expected a `(" head " ...)` form with exactly " arity
             " args after head (pattern is positional, "
             n " elements total). Widen with `_` placeholders, or with a `?&rest`"
             " / `_&` segment wildcard to absorb any number of forms — a segment"
             " may sit anywhere, so `(" head " ?&body <last>)` anchors on the"
             " final element whatever the body length.")

        (pos? segs)
        (str "Pattern head is a wildcard — arity-based diagnostic unavailable. "
             "Matcher requires at least " (- n segs) " elements in the target container.")

        (and (seq pattern)
             (or (capture-sym? (first pattern))
                 (blank-wildcard? (first pattern))))
        (str "Pattern head is a wildcard — arity-based diagnostic unavailable. "
             "Matcher still requires exactly " n " elements in the target container.")

        :else
        (str "Pattern head is not a literal symbol — exact-shape match required on "
             n " elements.")))

    (vector? pattern)
    (let [segs (count (filter segment? pattern))]
      (if (pos? segs)
        (str "Pattern is a vector of " (count pattern) " elements including " segs
             " segment wildcard(s) — matches vector forms of at least "
             (- (count pattern) segs) " elements.")
        (str "Pattern is a vector of " (count pattern)
             " elements — matches only vector forms of the same length.")))

    :else
    (str "Pattern is a scalar — matches only literal equality with `"
         (pr-str pattern) "`.")))

;; =============================================================================
;; Zipper walking
;; =============================================================================

(defn- walk-descendants
  "Return a lazy seq of every zloc reachable from `root` via z/next
   (depth-first, all descendants). Excludes the z/end? sentinel."
  [root]
  (->> (iterate z/next root)
       (take-while #(and % (not (z/end? %))))))

(defn- match-at-location
  "Return a match map with :line/:col/:match-str/:bindings, or nil."
  [pattern zloc]
  (when-let [result (r/rescue nil (match-pattern pattern zloc))]
    (let [[line col] (z/position zloc)]
      {:line      line
       :col       col
       :match-str (z/string zloc)
       :bindings  (:bindings result)})))

(defn- search-source
  "Walk every node (top-level and nested) of `source` looking for matches
   against `pattern`. Returns a vec of hit maps (without :file). Pure — no IO.

   Uses a single global DFS via `z/next` so position tracking is preserved
   for nested forms (z/subzip would reset line/col to 1)."
  [source pattern]
  (r/rescue
   []
   (let [root (z/of-string source {:track-position? true})]
     (->> (walk-descendants root)
          (keep #(match-at-location pattern %))
          vec))))

;; =============================================================================
;; File IO layer
;; =============================================================================

(defn- slurp-safe
  "Read file silently. Returns string or nil on any failure."
  [path]
  (r/rescue nil (slurp path)))

(def ^:private clj-exts
  "Extensions a structural search walks: every extension carto tracks.

   Derived, because the enumeration this replaced was #{clj cljs cljc edn} and
   a pattern therefore could not match inside a .cljd, .cljel, .bb, .cljr,
   .lpy, .cljrs or .cljw file that the index had happily stored forms for."
  sx/tracked-source-exts-bare)

(defn- expand-path
  "Expand a filesystem path into a seq of Clojure source files.
   Delegates to hive-system.fs.core/expand-path (DIP)."
  [path]
  (fs/expand-path path clj-exts))

(defn search-file
  "Walk every top-level form in a file, check pattern against all descendants.

   Input:  {:file str :pattern form}
   Output: [{:file :line :col :match-str :bindings}]

   Silent on read failures — returns [] rather than crashing."
  [{:keys [file pattern]}]
  (if-let [source (slurp-safe file)]
    (->> (search-source source pattern)
         (mapv #(assoc % :file file)))
    []))

(defn search-files
  "Aggregate search-file across multiple paths (files or directories).

   Input:  {:paths [str] :pattern form}
   Output: [{:file :line :col :match-str :bindings}]

   Each file is isolated — one bad file does not sink the whole search."
  [{:keys [paths pattern]}]
  (->> paths
       (mapcat expand-path)
       distinct
       (mapcat (fn [file]
                 (r/rescue [] (search-file {:file file :pattern pattern}))))
       vec))

;; =============================================================================
;; Rich comment — exercised patterns
;; =============================================================================

(comment
  ;; 1. Silent swallow — the classic "try, catch, return nil, lose the error".
  (def silent-swallow-pattern
    '(rescue nil
       ?body))

  (search-files
   {:paths   ["src"]
    :pattern silent-swallow-pattern})

  ;; 2. Log swallow — caught, logged, then nil. Still swallows the failure but
  ;;    at least leaves a breadcrumb. Captures the exception binding and msg.
  (def log-swallow-pattern
    '(try ?body (catch Exception ?e (log/warn ?e ?msg) nil)))

  (search-files
   {:paths   ["src"]
    :pattern log-swallow-pattern})

  ;; 3. Bare-symbol match — find every `defn` form with any name and any body.
  ;;    Demonstrates that scalar symbols match by name and that ?wildcards
  ;;    capture whole subforms regardless of shape.
  (def any-defn-pattern
    '(defn ?name ?args ?body))

  (search-files
   {:paths   ["src/hive_knowledge/cartography"]
    :pattern any-defn-pattern})

  ;; Pure-matcher smoke test — no file IO.
  (let [src  "(defn f [x] (try (inc x) (catch Exception _ nil)))"
        zloc (rewrite-clj.zip/of-string src {:track-position? true})]
    (->> (iterate rewrite-clj.zip/next zloc)
         (take-while #(and % (not (rewrite-clj.zip/end? %))))
         (keep #(match-pattern silent-swallow-pattern %))
         first))
  ;; => {:bindings {:body "(inc x)"}}
  )
