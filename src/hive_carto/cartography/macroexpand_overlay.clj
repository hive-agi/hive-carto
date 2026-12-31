;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.macroexpand-overlay
  "Second-pass call-graph overlay derived from `macroexpand-1`.

   Carto's primary call-graph pass reads the LSP/static AST of each
   file. Macros that synthesize calls at compile-time (defhandler,
   deftrifecta, defprop-*, integrant component fns, re-frame style
   reg-event-fx, etc.) are invisible to that pass — the macro form
   stays opaque, and the synthetic calls vanish from the graph. Every
   downstream milestone underestimates the call graph by that delta.

   This overlay closes the gap. Per top-level form in a scanned file:

     1. Read the form via tools.reader inside the file's loaded `*ns*`
        (so reader-conditional + alias-resolution work).
     2. `macroexpand-1` the form (one level — sufficient for hive's
        DSL macros which expand into recognizable defns/defmethods).
        Failures are non-fatal (fall back to the original form).
     3. `clojure.walk/postwalk` the expanded form, collecting every
        symbol that resolves to a var whose qualified name is keyed in
        the primary pass's `name->id` map.
     4. Emit a `:depends-on` KG edge per (caller, callee) pair seen,
        tagged `:source-type :macroexpanded :confidence 0.85`.

   M1.1 of the carto graph-native power-up
   (EPIC 20260430013944-45c4acca). Foundation — every later milestone
   relies on a complete call graph.

   Provenance contract
   -------------------
   Edges emitted by this overlay are NOT deduplicated against the
   primary pass. If the AST already saw the call, the macroexpand
   overlay still emits a parallel edge — different `:source-type`
   means different evidence, and downstream consumers (M2.7
   coverage-gap, M3.6 vcs-refactor) need both tiers visible.

   Safety
   ------
   `macroexpand-1` only invokes the macro fn — it does NOT eval the
   expanded form. Most macros are pure data transforms; the rare
   compile-time-side-effect macro (e.g. cljs `:require-macros`) is
   guarded by a try/catch that falls back to the unexpanded form. We
   never `eval` and never `load` arbitrary file content."
  (:require [clojure.set :as set]
            [clojure.string :as str]
            [clojure.tools.logging :as log]
            [hive-dsl.result :refer [rescue]]
            [hive-shape.fs.source-exts :as ext]
            [hive-shape.parse.forms :as shape-forms]
            [hive-shape.parse.tokens :as ptokens]
            [hive-carto.cartography.scan.digest :as digest]
            [hive-carto.cartography.source-forms :as source-forms]))

;; =============================================================================
;; Pure helpers — caller-name extraction
;; =============================================================================

(defn caller-short-name
  "Extract the short name of a top-level form's def target. Returns a
   string or nil. Tolerant of metadata wrappers (e.g. `(defn ^:private
   foo [] ...)` — clojure.core/defn already strips the meta in the
   second slot, but we coerce defensively)."
  [form]
  (when (and (seq? form) (>= (count form) 2))
    (let [head (first form)
          nm   (second form)]
      (when (and (symbol? head) (ptokens/def-form? head) (symbol? nm))
        (name nm)))))

(defn qualify-caller
  "Build the qualified-name of a top-level form's def target inside
   `ns-name`. Returns nil when the form is not a recognizable def."
  [ns-name form]
  (when-let [short (caller-short-name form)]
    (str ns-name "/" short)))

(defn source-addresses
  "Map {1-based-start-line -> semantic address} for the top-level forms of
   `source` under `ns-name`, addressed exactly as the scan index addresses
   them (`scan.digest/form->qn` over the hive-shape outline).

   Where a line carries both a wrapper and a nested definition, the
   outermost form wins. Returns {} for source with no outline."
  [ns-name source]
  (reduce (fn [acc form]
            (let [line (:line form)]
              (if (and line (:name form) (not (contains? acc line)))
                (assoc acc line (digest/form->qn ns-name form))
                acc)))
          {}
          (:forms (shape-forms/file-outline source))))

;; =============================================================================
;; Pure helpers — callee resolution
;; =============================================================================

(defn- resolve-symbol-qn
  "Resolve `sym` to a fully-qualified \"ns/name\" string inside ns-obj.
   Returns nil when the symbol does not resolve to a var."
  [ns-obj sym]
  (when (and (symbol? sym) ns-obj)
    (rescue nil
      (when-let [v (ns-resolve ns-obj sym)]
              (let [m (meta v)]
                (when-let [ns'  (some-> m :ns ns-name str)]
                  (when-let [nm' (some-> m :name name)]
                    (str ns' "/" nm'))))))))

(defn collect-callee-qns
  "Walk `expanded-form` collecting symbols that resolve (in `ns-obj`) to a
   var whose qualified name is a key in `name->id`, split by whether the
   occurrence is inside a `(quote ...)` form.

   Returns {:unquoted #{qn...} :quoted #{qn...}}. A symbol appearing both
   quoted and unquoted anywhere in `expanded-form` lands in BOTH sets —
   `form->edges` uses :unquoted to decide the :macroexpanded edge and
   :quoted to decide the :quoted-symbol edge, so a symbol seen both ways
   yields the stronger (:macroexpanded) tier and may also yield the
   weaker one, per the overlay's dual-tier contract.

   `clojure.walk/postwalk` cannot track quote context — it visits every
   leaf symbol with no memory of the branch it hangs off — so this is a
   plain recursive walk instead: a `(quote x)` form routes its body
   through the quoted accumulator and does not re-enter unquoted tracking
   on the way back out. A symbol a late-bound `(requiring-resolve 'ns/f)`
   or `(resolve 'ns/f)` names is quoted, not called.

   Pure-ish: side-effect surface lives in `ns-resolve` (no IO).
   Tolerates nil ns-obj (returns empty sets)."
  [ns-obj name->id expanded-form]
  (if (nil? ns-obj)
    {:unquoted #{} :quoted #{}}
    (let [resolve-qn (fn [node]
                        (when (symbol? node)
                          (when-let [qn (resolve-symbol-qn ns-obj node)]
                            (when (contains? name->id qn) qn))))
          unquoted    (transient #{})
          quoted      (transient #{})
          walk!       (fn walk! [node in-quote?]
                        (cond
                          (and (seq? node) (= 'quote (first node)) (= 2 (count node)))
                          (walk! (second node) true)

                          (symbol? node)
                          (when-let [qn (resolve-qn node)]
                            (conj! (if in-quote? quoted unquoted) qn))

                          (coll? node)
                          (run! #(walk! % in-quote?) node)

                          :else nil))]
      (walk! expanded-form false)
      {:unquoted (persistent! unquoted) :quoted (persistent! quoted)})))

;; =============================================================================
;; Pure helpers — macroexpand-1 with safety net
;; =============================================================================

(defn safe-macroexpand-1
  "Macroexpand `form` one level inside `ns-obj`. Returns the expanded
   form, or the original form on any failure. Never throws.

   Macros are invoked by `macroexpand-1` to compute their expansion;
   pathological macros that side-effect at compile-time are caught
   here and the un-expanded form is used so the overlay stays read-
   only w.r.t. the host JVM."
  [ns-obj form]
  (try
    (binding [*ns* (or ns-obj *ns*)]
      (macroexpand-1 form))
    (catch Throwable t
      (log/debug "macroexpand-1 fallback for form head"
                 (when (seq? form) (first form))
                 (ex-message t))
      form)))

;; =============================================================================
;; Pure helpers — form reader
;; =============================================================================

;; =============================================================================
;; Per-form edge extraction (pure, given ns-obj + name->id)
;; =============================================================================

(defn- edges-for-tier
  "Build edge maps from `caller-id` to every `callee-qn` in `qns` that
   resolves through `name->id` and is not a self-loop, tagged with
   `source-type` / `confidence`. Pure."
  [caller-id name->id qns source-type confidence]
  (into []
        (comp
         (keep (fn [callee-qn]
                 (when-let [cid (get name->id callee-qn)]
                   (when (not= cid caller-id)
                     {:from        caller-id
                      :to          cid
                      :relation    :depends-on
                      :source-type source-type
                      :confidence  confidence})))))
        qns))

(defn form->edges
  "Extract macroexpand-overlay edges for a single top-level `form`.

   Returns a vec of edge maps in the same shape as scan.clj's primary
   pass — :from / :to are entry-ids drawn from `name->id`. A symbol seen
   outside `quote` yields a `:macroexpanded` / 0.85 edge; a symbol seen
   ONLY inside `quote` (e.g. `(requiring-resolve 'ns/f)`, `(resolve
   'ns/f)`) yields a `:quoted-symbol` / 0.6 edge instead — a quoted
   symbol is a late-bound reference, not a call. A symbol seen BOTH
   quoted and unquoted yields the :macroexpanded edge (the unquoted
   occurrence is a real call) and may also yield the :quoted-symbol one.

   `line->address` maps a form's 1-based start line to the address the
   index gave it (see `source-addresses`); it is what makes a defmethod
   resolve to `ns/name::dispatch` rather than the bare `ns/name` that
   `qualify-caller` can build. Absent or missing a line, the bare name
   is used.

   Returns an empty vec when:
     - the form is not a recognizable def (no caller name)
     - the caller-qn is not in name->id (caller wasn't indexed)
     - the walk yields no resolvable callees in scope"
  ([ns-obj name->id form]
   (form->edges ns-obj name->id form nil))
  ([ns-obj name->id form line->address]
   (let [ns-str    (some-> ns-obj ns-name str)
         caller-qn (or (get line->address (:line (meta form)))
                       (when ns-str (qualify-caller ns-str form)))
         caller-id (when caller-qn (get name->id caller-qn))]
     (if-not caller-id
       []
       (let [expanded        (safe-macroexpand-1 ns-obj form)
             {:keys [unquoted quoted]} (collect-callee-qns ns-obj name->id expanded)
             quoted-only     (set/difference quoted unquoted)]
         (into (edges-for-tier caller-id name->id unquoted :macroexpanded 0.85)
               (edges-for-tier caller-id name->id quoted-only :quoted-symbol 0.6)))))))

;; =============================================================================
;; Per-file orchestration
;; =============================================================================

(defn collect-file-edges
  "Read `file-path` (best-effort), find its loaded ns, and emit
   macroexpand-overlay edges. Returns an empty vec when:
     - the ns is not loaded in this JVM (cannot resolve macros / aliases)
     - the file cannot be slurped
     - the file contains no def-shaped forms whose caller is in name->id

   Reading happens with `*ns*` bound to the file's loaded namespace, so
   `::alias/kw` resolves instead of halting the reader mid-file. Caller
   addresses come from `source-addresses` — the raw source text — so a
   dispatch value the reader rewrote cannot mis-key the edge.

   Per-file failures never propagate — the overlay is best-effort."
  [file-path ns-name name->id]
  (try
    (let [ns-obj (find-ns (symbol ns-name))]
      (if-not ns-obj
        []
        (let [src       (slurp file-path)
              addresses (rescue {} (source-addresses ns-name src))
              forms     (binding [*ns* ns-obj]
                          (into [] (mapcat #(source-forms/read-forms src %))
                                (ext/reader-passes-for-path file-path)))]
          (into []
                (mapcat (fn [form] (form->edges ns-obj name->id form addresses)))
                forms))))
    (catch Throwable t
      (log/debug "collect-file-edges aborted for" file-path (ex-message t))
      [])))

(defn collect-macroexpand-edges
  "Sweep `file-ns` ({file-path → ns-string}) and produce the full
   macroexpand-overlay edge set keyed against `name->id`. Concatenates
   per-file results; per-file errors are isolated via try/catch in
   `collect-file-edges`.

   Pure-ish: the impure surface is `slurp` + `find-ns` + `ns-resolve`
   + `macroexpand-1` — none of which evaluate user code (macros run
   their fn body to compute the expansion, which is the only required
   leakiness of macroexpand-1)."
  [file-ns name->id]
  (when (and (map? file-ns) (map? name->id) (seq file-ns))
    (let [out (reduce
               (fn [acc [file-path ns-name]]
                 (when-not (and (string? file-path)
                                (string? ns-name)
                                (not (str/blank? ns-name)))
                   (throw (ex-info "collect-macroexpand-edges: bad entry"
                                   {:file file-path :ns ns-name})))
                 (into acc (collect-file-edges file-path ns-name name->id)))
               []
               file-ns)]
      out)))
