;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.scope-hint
  "Scope-provenance diagnostics shared by every carto query handler.

   Pure leaf: no I/O, no carto state, `clojure.string` only.

   A handler that resolved its scope from the MCP server's working directory
   answers a different question than the caller asked. These fns turn that
   into result-envelope keys (`:scope-source`, `:hint`) instead of an
   unattributed zero."
  (:require [clojure.string :as str]
            [hive-carto.cartography.scope-source :as scope-source]))

(defn guessed-scope?
  "True when `scope-source` says the scope was inferred from the SERVER cwd
   (:server-cwd, or its legacy spelling :derived-from-cwd). A scope resolved
   from the caller's own cwd is not a guess about the caller's project."
  [scope-source]
  (scope-source/inferred? scope-source))

(defn- literal-metachars?
  "True when `name-pattern` carries glob metacharacters yet will be matched
   literally — i.e. `match-mode` is neither :glob nor :regex and the pattern is
   not /regex/-delimited."
  [name-pattern match-mode]
  (boolean
   (and (string? name-pattern)
        (not (contains? #{:glob :regex} match-mode))
        (not (and (str/starts-with? name-pattern "/")
                  (str/ends-with? name-pattern "/")))
        (some #{\* \?} name-pattern))))

(defn zero-hit-hint
  "Diagnostic string for a query that matched nothing, or nil when there is
   nothing to warn about.

   Input: {:hit-count int :scope any :scope-source kw :name-pattern any
           :match-mode kw}
   Fires when the searched scope was inferred from the server working directory
   rather than named by the caller, and when a metachar-bearing :name-pattern
   was matched literally. Both clauses are optional — a handler with no
   name-pattern simply passes neither key."
  [{:keys [hit-count scope scope-source name-pattern match-mode]}]
  (when (zero? (or hit-count 0))
    (let [hints (cond-> []
                  (guessed-scope? scope-source)
                  (conj (str "scope " (pr-str (str scope))
                             " was INFERRED from the MCP server's working directory, "
                             "not named by you - pass :scope <project-id>, :paths [...] "
                             "or :file <path> to search the project you meant."))

                  (literal-metachars? name-pattern match-mode)
                  (conj (str "name-pattern " (pr-str name-pattern) " was matched LITERALLY "
                             "(exact equality) but holds glob metacharacters - pass "
                             ":match-mode \"glob\" for wildcard matching.")))]
      (when (seq hints) (str/join " " hints)))))

(defn tag-search-hint
  "Diagnostic for a zero-hit TAG search (carto_search / multi_search), or nil.

   A tag search interprets each pattern in a mode the caller never sees, and the
   two defaults are the ones that surprise: a bare `:name-pattern` is EXACT (not
   substring) and a bare `:ns-pattern` is a PREFIX (not substring). Naming the
   mode turns an unexplained 0 into a next step.

   A pattern holding `*` is a GLOB, where only `*` is special: a regex typed
   without slashes (`handle-.*`, `^run|walk$`) is matched literally and answers
   0. When such a pattern carries regex syntax the hint says so and names the
   `/.../` spelling (tool an earlier bug report).

   Input: {:hit-count int :name-pattern any :name-mode kw
           :ns-pattern any :ns-mode kw} — modes come from
   `hive-carto.artisan.carto.read.search/{name,ns}-pattern-mode`."
  [{:keys [hit-count name-pattern name-mode ns-pattern ns-mode]}]
  (when (zero? (or hit-count 0))
    (let [regex-chars #{\^ \| \( \) \[ \] \{ \} \\}
          ;; `.` is part of every namespace, so it marks a regex only in a
          ;; name, and only as `.*` / `.+` / `.?`
          regex-ish (fn [p dot?]
                      (and (string? p)
                           (or (boolean (some regex-chars p))
                               (and dot? (some #(str/includes? p %) [".*" ".+" ".?"])))))
          glob-note (fn [label p]
                      (str label " " (pr-str p) " was read as a GLOB, where only * is"
                           " special; its regex syntax was matched literally. Wrap it"
                           " in /.../ for a regex (e.g. \"/" p "/\")."))
          hints (cond-> []
                  (= :exact name-mode)
                  (conj (str "name-pattern " (pr-str name-pattern) " was matched EXACTLY "
                             "(whole name equality) - use /regex/ for a substring "
                             "match, or * for a glob."))

                  (and (= :glob name-mode) (regex-ish name-pattern true))
                  (conj (glob-note "name-pattern" name-pattern))

                  (= :prefix ns-mode)
                  (conj (str "ns-pattern " (pr-str ns-pattern) " was matched as a PREFIX "
                             "(not a substring) - a namespace must START with it; "
                             "use *" ns-pattern "* for a contains match."))

                  (and (= :glob ns-mode) (regex-ish ns-pattern false))
                  (conj (glob-note "ns-pattern" ns-pattern)))]
      (when (seq hints) (str/join " " hints)))))

(defn- unindexed-hint
  "The blind-scope message of a scope that was never indexed, naming the
   index `index-probe` probed (:edges or forms)."
  [scope index-probe]
  (str "scope " (pr-str (str scope)) " has NO indexed "
       (if (= :edges index-probe) "relation edges" "forms")
       " - this 0 means carto cannot SEE this scope, NOT that the "
       (if (= :edges index-probe) "relation is absent" "form is absent") ". "
       "Run `carto scan :scope " (str scope) "` first (or `carto auto scope=" (str scope)
       "`, which also indexes a worktree's delta), then repeat the query."))

(defn- starved-hint
  "The blind-scope message of a scope whose edge layer is a trickle."
  [scope edge-density]
  (str "scope " (pr-str (str scope)) " has a STARVED edge layer: its last full "
       "scan stored "
       (if edge-density (format "%.3f" edge-density) "too few")
       " call-edges per indexed form. Edges EXIST, so this is not an "
       "unindexed scope, but too few to trust a 0 from a relation query — "
       "the layer was most likely built by incremental trickle rather than a "
       "full pass. Rerun `carto scan :scope " (str scope) " :force true` and "
       "repeat the query."))

(defn blind-scope-hint
  "Diagnostic for a zero-hit query whose SCOPE holds nothing of the kind the
   query reads, or whose last scan could not build it, or nil.

   This clause outranks every other: when carto cannot SEE a scope, advice
   about pattern modes is worse than silence — it sends the caller to retry
   with `/regex/`, get another 0, and conclude the code does not exist. That
   is the blind-vs-absent confusion.

   Input: {:hit-count int :scope any :indexed? bool :index-probe kw
           :degraded? bool :degraded keyword :starved? bool :edge-density double}.
   `indexed?` must be FALSE and `degraded?` / `starved?` TRUE (not merely
   falsey/truthy) to fire, so a caller that could not determine index state
   says nothing rather than guessing.

   Three blindnesses, in decreasing certainty. A `:source-only` scope was last
   scanned source-only — it holds forms but no call-graph edges, so the generic
   'run carto scan' remedy just reproduces the same 0. A `:classpath-unavailable` scan can hold project
   edges but lacks dependency definitions, so a missing dependency callee is
   UNKNOWN, not an authoritative empty caller set. An `indexed?`-false scope
   was never indexed at all, and a plain scan fixes it. A `starved?` scope HAS
   edges — so neither of the first two fires — but so few per indexed form
   that the layer is a trickle rather than a graph, which a presence test
   cannot express.

   :index-probe names WHICH index was probed and so what the 0 means:
   :forms (the snippet index, what search/definition read) or :edges (the
   relation graph, what callers/callees/implements read). They are not the
   same emptiness — a scope can hold every form and no edges — and naming
   the wrong one sends the caller to re-run a scan that already succeeded."
  [{:keys [hit-count scope indexed? index-probe degraded? degraded starved? edge-density]}]
  (when (zero? (or hit-count 0))
    (cond
      (= :classpath-unavailable degraded)
      (str "scope " (pr-str (str scope)) " was scanned with an UNAVAILABLE CLASSPATH: "
           "dependency definitions are missing. This 0 may be INCOMPLETE, "
           "not proof that the dependency callee has no callers. Restore the "
           "classpath and force a full scan before trusting this negative result.")

      (true? degraded?)
      (str "scope " (pr-str (str scope)) " was last scanned SOURCE-ONLY: that scan "
           "indexed forms but wrote NO call-graph edges, so this 0 means carto is "
           "BLIND to the relation, NOT that the relation is absent. "
           "Rerun `carto scan :scope " (str scope) " :force true` with the analysis "
           "sidecar up — without :force the delta gate skips it as up-to-date.")

      (false? indexed?)
      (unindexed-hint scope index-probe)

      (true? starved?)
      (starved-hint scope edge-density))))

(defn outside-index-hint
  "Diagnostic for a zero-hit query whose absolute-path scope lies outside the
   root its project was indexed under (`:index-reason :scope-outside-index`),
   or nil. Input: {:hit-count int :scope any :index-reason kw :index-root str}."
  [{:keys [hit-count scope index-reason index-root]}]
  (when (and (zero? (or hit-count 0)) (= :scope-outside-index index-reason))
    (str "scope " (pr-str (str scope)) " is not under " (pr-str (str index-root))
         ", the root its project was indexed under - this 0 means carto cannot SEE "
         "the scope as spelled, NOT that the relation is absent. Pass the indexed "
         "path or the project-id.")))

(defn scope-report
  "Result-envelope keys attributing the scope a command searched AND the health
   of the index it answered from.

   Returns {:scope-source kw} always, plus {:hint str} when a diagnostic fires
   and {:index {:indexed? bool :probe kw :reason kw :index-root str :degraded?
   bool :degraded kw :edges-absent? bool :starved? bool :edge-density double}}
   carrying whichever index facts the caller determined — absent keys mean
   UNDETERMINED, never healthy. A degraded scan also carries its structured
   reason and :warnings even when a query found hits (those hits may exclude
   dependency definitions). `outside-index-hint`, then `blind-scope-hint`, win
   outright when they apply: there is no point explaining pattern modes for a
   scope carto could not see, or whose edges its last scan never built. Merge
   into a handler's response map."
  [m]
  (let [hint  (or (outside-index-hint m) (blind-scope-hint m) (zero-hit-hint m))
        facts (cond-> {}
                (contains? m :indexed?)      (assoc :indexed? (:indexed? m))
                (:index-reason m)            (assoc :reason (:index-reason m))
                (:index-root m)              (assoc :index-root (:index-root m))
                (contains? m :degraded?)     (assoc :degraded? (:degraded? m))
                (:degraded m)                (assoc :degraded (:degraded m))
                (contains? m :edges-absent?) (assoc :edges-absent? (:edges-absent? m))
                (contains? m :starved?)      (assoc :starved? (:starved? m))
                (contains? m :edge-density)  (assoc :edge-density (:edge-density m)))
        facts (cond-> facts
                (and (seq facts) (:index-probe m))
                (assoc :probe (:index-probe m)))]
    (cond-> {:scope-source (:scope-source m)}
      (seq facts) (assoc :index facts)
      (seq (:warnings m)) (assoc :warnings (vec (:warnings m)))
      (:log-path m) (assoc :log-path (:log-path m))
      hint (assoc :hint hint))))
