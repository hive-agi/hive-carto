;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.tools
  "MCP tool definition + dispatch facade for codebase-map.

   Pure facade: routes commands to handler sub-namespaces:
     handlers/core        — scan, status, ns, fn, impact, stale, sync, carto-editing-status
     handlers/form-ops    — read-form, write-form, insert-form, delete-form
     handlers/structural  — structural-search, structural-grep, try-finally-scan,
                            ensure-require, ns-edit
     handlers/kg-queries  — carto_definition/callers/callees/implements/search,
                            carto_cut_edges, carto_verify_isomorphism
     handlers/composites  — extract-namespace, rename-symbol, prune-requires,
                            carto_move_forms, carto_update_callers_requires"
  (:require [clojure.string :as str]
            [hive-spi.log.ports :as log]
            [hive-dsl.result :as r]
            [hive-weave.safe :as safe]
            [hive-carto.cartography.command-resolve :as cmd-resolve]
            [hive-carto.cartography.handlers.common
 :refer
 [text-result
  error-result
  normalize-params
  coerce-qn
  strip-transport-params
  caller-actor-id
  transport-param-keys
  dry-run-as-preview
  merge-payload]]
            [hive-carto.cartography.handlers.auto :as auto]
            [hive-carto.cartography.handlers.core :as core]
            [hive-carto.cartography.handlers.form-ops :as form-ops]
            [hive-carto.cartography.handlers.read-file :as read-file]
            [hive-carto.cartography.handlers.edn-ops :as edn-ops]
            [hive-carto.cartography.handlers.structural :as structural]
            [hive-carto.cartography.handlers.kg-queries :as kg-queries]
            [hive-carto.cartography.handlers.composites :as composites]
            [hive-carto.cartography.handlers.extract-helper :as extract-helper]
            [hive-carto.cartography.handlers.recipes :as recipes]
            [hive-carto.cartography.handlers.refactor-tx :as refactor-tx]
            [hive-carto.cartography.handlers.rewrite :as rewrite]
            [hive-carto.cartography.handlers.speculate :as speculate]
            [hive-carto.cartography.handlers.semantic-grep :as semantic-grep]
            [hive-carto.cartography.handlers.detectors :as detectors]
            [hive-carto.cartography.handlers.multi-search :as multi-search]
            [hive-carto.cartography.handlers.refs :as refs]
            [hive-carto.cartography.handlers.transform :as transform]
            [hive-carto.cartography.handlers.coll-insert :as coll-insert]
            [hive-carto.cartography.handlers.action :as action]
            [hive-carto.cartography.handlers.datalog-carto :as datalog-carto]
            [hive-carto.cartography.handlers.schema :as schema-cmd]
            [hive-carto.cartography.handlers.test-ops :as test-ops]
            [hive-carto.cartography.handlers.test-scaffold :as test-scaffold]
            [hive-carto.cartography.op-schemas :as op-schemas]
            [hive-carto.cartography.detectors.core :as det]
            [hive-carto.cartography.handlers.formulas :as formulas]
            [hive-carto.cartography.handlers.relocate :as relocate]
            [hive-spi.schema.capability :as spi-cap]
            [hive-carto.cartography.capability :as capability]
            [hive-carto.cartography.handlers.tidy :as tidy]
            [hive-carto.cartography.handlers.candidate-preview :as candidate-preview]
            [hive-carto.cartography.anchor-annotate :as annotate]
            [hive-carto.cartography.scope :as carto-scope]
            [hive-carto.cartography.handlers.contract-density :as contract-density]
            [hive-carto.cartography.handlers.mallify :as mallify]
            [hive-carto.cartography.handlers.patterns :as patterns]
            [hive-carto.cartography.handlers.ask :as ask-handler]
            [hive-carto.cartography.handlers.polyglot :as polyglot]
            [hive-carto.cartography.handlers.multi-ops :as multi-ops]
            [hive-carto.cartography.handlers.multi.ports :as multi-ports]
            [hive-carto.cartography.handlers.types :as types-cmd]
            [hive-carto.cartography.param-coerce :as param-coerce]
            [hive-carto.cartography.worktree :as wt]
            [hive-carto.cartography.admission :as admission]
            [hive-carto.carto-editing.operation-events :as operation-events]
            [hive-carto.cartography.handlers.multi.budget :as budget]
            [hive-carto.cartography.handlers.fixture :as fixture]
            [hive-carto.cartography.param-guard :as param-guard]
            [hive-carto.cartography.handlers.worktree :as worktree-cmd]
            [hive-carto.cartography.form-insert :as form-insert]
            [hive-carto.cartography.param-alias :as param-alias]
            [hive-carto.cartography.write-scope :as write-scope]
            [hive-carto.carto-editing.edit-progress :as edit-progress]
            [hive-carto.carto-editing.edit-outcome :as edit-outcome]
            [hive-weave.pool :as pool]
            [hive-carto.cartography.handlers.comment-ops :as comment-ops]
            [hive-carto.cartography.scope-path :as scope-path]
            [hive-carto.carto-editing.stripe-lock :as sl]
            [hive-carto.cartography.handlers.guard :as guard-cmd]
            [hive-carto.cartography.handlers.ns-dag :as ns-dag]
            [hive-carto.cartography.handlers.impact-tests :as impact-tests]
            [hive-carto.cartography.handlers.history :as history]
            [hive-carto.cartography.handlers.mutants :as mutants]
            [hive-carto.cartography.handlers.refactor-queue :as refactor-queue]
            [hive-carto.cartography.handlers.files-fanout :as files-fanout]
            [hive-carto.cartography.scope-source :as scope-source]
            [hive-carto.cartography.config :as config]
            [hive-carto.cartography.handlers.multi.op :as op]))

;; =============================================================================
;; Public Re-exports (consumed by hive-mcp via requiring-resolve)
;; =============================================================================

(def scan-state-snapshot
  "Public read-only snapshot of scan state. Delegated to handlers.core."
  #'core/scan-state-snapshot)

;; =============================================================================
;; Help
;; =============================================================================

(def ^:private help-text
  "Prose half of the help payload. The command LISTING is not here — it is
   derived from `handlers` in `help-payload`, below, so it cannot drift."
  {:description "Structural codebase cartography - persistent form-level map with KG edges"
   :usage       {"scan-polyglot" "Index a scope's NON-Clojure sources into carto through the polyglot analyzer (tree-sitter engine), producing the same snippets + KG edges a Clojure scan produces: forms addressed <module>/<name>, tagged lang:<ext>, file:, line:, vis:, and :depends-on edges from the call/import graph. Complements `scan` (which is Clojure-only); neither sees the other's files. A scope-wide index WRITE (async, like `scan`) - an explicit scope is required. Returns a scan-id immediately; follow it with command='status', which names the phase the scan is in (engine-index / engine-nodes / engine-edges / index / kg / hashes) and how long it has been there. Params: scope|directory (required), mode (fast|moderate|full, default fast), binary (engine path override)."
                "help"                 "This listing: every command the dispatcher accepts (derived from the handler table, so it cannot go stale) plus per-command usage prose. :undocumented names the commands this :usage map has no prose for."
                 "multi"                "N carto commands in ONE call - the default shape whenever a task needs more than one. Params: ops (required, a vector of op-specs) plus ANY other top-level param, which becomes a SHARED DEFAULT merged UNDER every op, so :scope is written once for the batch and an op may still override it. An op-spec is a map {:command read-form :qn a/b}, a vector [read-form {:qn a/b}], or a bare command string. Each op's payload is DECODED into the batch response, so N calls answer as ONE JSON document instead of N JSON strings nested inside one. A param string $ref:$0.dot.path resolves against an earlier op's payload ($0 alone is that whole payload; a numeric path segment indexes a sequential). Ops run in order; parallel? true fans a read-only, ref-free batch out and is REFUSED loudly - never silently downgraded - for a batch that writes or uses refs. stop-on-error? true halts after the first failing op; otherwise every op runs and each row carries its own :ok?, :ms and payload. Cap 50 ops; multi cannot nest."
                 "carto_verify_emit-types" "Emit the malli m/=> schemas registered in THIS JVM as a clj-kondo :type-mismatch imports config under the project's .clj-kondo/. Registry-sourced: a namespace contributes only once it has been loaded, so pass :nses to force the ones you want. Idempotent - re-emitting identical config reports :unchanged. Params: scope|directory, nses (seq of ns names, optional)"
                 "describe"             "Machine-readable capability contract, derived from the same malli op-schemas that validate at the op boundary. With of='<command>': that command's summary, stability, effects, declaration status, required/optional params (each with type, description, enum, default, aliases) and runnable examples. Without of: the catalog of declared commands plus declaration coverage (declared/schematized/total) and the names still undeclared. Params: of (command name; separator-insensitive, resolved exactly like :command)"
                 "auto"                 "Smart entrypoint - full scan on cold scopes, incremental sync on warm scopes, no-op when fresh. REQUIRES scope (project-id or abs path) | scopes | directory - refuses to silently target the server cwd. Params: scope|scopes|directory, paths (force-rescan, optional)"
                 "scan"                 "Index codebase(s) (async). REQUIRES scope (project-id or abs path) | scopes (seq - multi-project) | directory (abs path) - refuses to silently target the server cwd."
                 "status"               "Check async scan progress. Params: scope"
                 "fixture-open"         "Fork a reproducible run of a fixture repo (acme-*) at its baseline tag, in its own git worktree through yggdrasil. Answers the run's path and scope (<fixture>@fx-<run>, the id carto derives for that path); index it with `auto :directory <path>`. The fixture checkout is never touched. Needs hive-yggdrasil-storage on the classpath. Params: directory (fixture repo, required), baseline (ref, default baseline), run-id, fixture (name)"
                 "fixture-drift"        "What an open fixture run changed since its baseline: :clean?, :files, :head. Params: scope (the run's <fixture>@fx-<run>)"
                 "fixture-reset"        "Put an open fixture run back at its baseline: its carto index purged and its worktree re-forked at the baseline sha. Re-index with `auto :directory <path>`. Params: scope (the run's <fixture>@fx-<run>)"
                 "fixture-close"        "Remove an open fixture run: branch and worktree dropped, its carto index purged. Refuses any scope the fixture registry did not mint, so a real project's index is never wiped. Params: scope (the run's <fixture>@fx-<run>)"
                 "worktree-enter"       "Create or reuse a git worktree of a repo NESTED in a multi-repo workspace root (the root need not be a git repo). Answers path, branch, base and the carto scope <parent-id>@<branch>, indexed as a delta of the parent's index. Params: workspace (or directory), repo (name under workspace, or absolute path; required), branch (required), base (ref for a new branch), worktrees-root, sync? (default true)"
                 "worktree-list"        "Every worktree of repo, or of every repo under workspace, with its carto scope. Params: workspace (or directory), repo"
                 "worktree-leave"       "Remove the worktree of repo on branch and purge its carto scope. Params: workspace (or directory), repo, branch (required), delete-branch?, discard?, purge? (default true)"
                 "worktree-reap"        "Purge the worktree scopes of a main checkout that git says are gone (admin entry pruned), COPY FIRST: each scope's rows, edges and scan-state are archived to <carto data dir>/reaped/<scope-id>-<ms>.edn before it is purged. A worktree git still registers (dir missing, prunable, locked) is deferred, never purged. Dry-run by default. Params: scope (main checkout, required), i-mean-it (true to act)"
                 "fixture-list"         "Every open fixture run (fixture, baseline, path, scope). No params."
                 "cancel"               "Graceful cancel - clear scan-state for a scope (atom + persisted KG row). Use to unstick orphaned :running scopes after a JVM crash. Params: scope"
                 "reset-scope"          "Hard reset - force-clear scan-state regardless of prior status. Equivalent to cancel today; semantics will diverge once a heartbeat layer lands. Params: scope"
                 "guard-status"         "Every carto file-lock stripe held right now: stripe, holder id, the operation holding it (command and caller), thread, liveness (live | abandoned = its caller gave up | dead), how long it has been held, and the files. No params."
                 "guard-release"        "Reclaim one carto file-lock stripe from its holder, the reclaim path a carto/file-locked refusal names. Without force only a dead or abandoned holder is reclaimed; force=true also takes it from a live one. A reclaimed holder's later writes are refused (carto/lock-revoked). Params: stripe (number from the refusal or guard-status) | file, force"
                 "ns"                   "Namespace API surface. Params: namespace (required), scope"
                 "fn"                   "Function details + callers + callees. Params: qn (required; legacy alias: function), scope"
                 "impact"               "What breaks if target changes. Params: qn or namespace (required; legacy alias: function), scope, depth, paths (keep only dependents under these paths, relative to the scope root)"
                 "impact-tests"         "Changed files (or a git range) -> the TEST NAMESPACES that must run. The selector is pure (`query.impact-tests`) over three rules: a changed file that IS a test, the reverse :depends-on closure of the qns indexed in the changed files, and an ns :require of an affected namespace, the affected set being closed TRANSITIVELY under reverse :require through every namespace (changed, reached by the closure, or requiring an affected one at any depth: the macro/defmethod/registry/helper-chain dependency the call graph cannot see). A test is a *-test namespace or one with an indexed deftest/defspec. A deleted or renamed-away source is placed by its path under a source root (git ranges diff with --no-renames) and seeds the require closure (:vanished-files). Every selected test carries its justifying :path and :via (:changed-file, :qn-closure or :ns-require); changed files the graph cannot place are listed under :unresolved-files, placed-but-unindexed ones under :unindexed-files, and EITHER makes the answer :complete? false and :run-all? true (named under :incomplete): a gate MUST then run every test, never just :tests. FAILS LOUD - an unindexed, blind (edges without entries), degraded or stale scope answers an :error with the verdict, never an empty :tests. Params: files | paths (changed files, abs or relative to the repo), base + head (a git range -> git diff --name-only --no-renames base...head), scope | directory (the repo), depth (hop cap; default unbounded)"
                 "stale"                "Detect changed files vs stored hashes. Params: scope"
                 "schema"               "What is CONTRACTED here, and by what. Reads the :has-schema payload the scanner already emits (malli m/=> and clojure.spec fdef alike), which was previously reachable only by hand-written datalog. With qn: the contract constraining that exact fn. With ns-pattern: every contract whose subject is in that namespace prefix. With neither: the scope's contract inventory, split by dialect under :by-head. :count is the full match count even when :limit truncates the listing. Complements `contract-density` (which measures what is MISSING) and `carto callers` on a schema var (which answers the converse — what embeds it). Params: scope, qn, ns-pattern, head (\"=>\" | \"fdef\"), limit"
                 "types"                "What is TYPED here, in ANY notation, and how far the STATIC evidence climbs the verification ladder. Notations are an OPEN dialect registry — malli, clojure.spec, Typed Clojure, ansatz, hive-schemas test facets, Clojure host types (defprotocol/defrecord/deftype), and the polyglot engine's own Type/Interface/Enum/Class rows — so adding a language is registering a dialect, never a carto edit; the installed chain comes back as :dialects on every answer. TWO LEGS, and the difference matters: `index` sees every indexed form across every language but is BLIND to t/ann, t/defalias and malli schema bodies, because the scanner mints no entry for them; `source` reads the files the index names and sees them. Default \"both\" — an index-only answer reports a fully annotated namespace as untyped. :ladder counts evidence per rung (structural < malli < typed < generative < proof, the SAME vocabulary CARTO-VERIFY certificates use) and names the highest reached; its :evidence/rung is always :static-index, i.e. what is WRITTEN, never what a verifier discharged. Params: scope, ns-pattern, qn (EXACT; matches a type's own qn OR the subject it constrains), dialect, kind, tier, source (both|index|source), limit, max-files"
                 "sync"                 "Incremental update: re-scan changed files. REQUIRES scope (project-id or abs path) | directory - refuses to silently target the server cwd. Params: scope, paths, background (true = dispatch in the background and poll command='status', the same shape as scan; a stale set of more than a few files exceeds the 120 s call bound synchronously. Not `async`: the host dispatcher consumes that key itself)"
                 "carto-editing-status" "Pipeline health (6 events + 4 interceptors). No params."
                 "read-form"            "Form-level nav: qn -> content + callers/callees. Params: qn, scope, mode, file"
                 "read-file"            "File/region enriched read - carto as the default read path. Per-form callers/callees/implements + docstring + staleness, file-level relations (inbound/outbound grouped by ns, fan-in/out, impact-radius) + a 'how this file relates to the codebase' synthesis. mode=raw returns the LITERAL file text (exact bytes, incl. standalone ;; comments + whitespace + non-.clj files) with no KG enrichment. Params: file (required), scope, mode (auto|full|minimal|raw), start-line, end-line (region)"
                 "write-form"           "Surgical form edit via rewrite-clj. Params: qn, new-body, scope, file, preview?, target-line?, target-col? (inline-patch: replace inner sexp at target-line+target-col inside qn form; new-body = single form). Nameless positional mode: omit qn, pass file + target-line to replace the whole top-level form at that line"
                 "delete-form"          "Surgical form removal. Params: qn, scope, file, preview?, target-line? (1-based coordinate to disambiguate same-named duplicate definitions)"
                 "insert-form"          "Insert a top-level form. Params: file, new-body, after/before (qualified anchor names, NOT form text), or qn/anchor/function plus position before|after, preview?. Missing or ambiguous anchors, contradictory directions, position/target-line without an anchor, and target-line with an anchor are refused; only an unanchored request appends at EOF."
                 "create-file"          "Create a new file via :patch/create-file (refuses to clobber). Params: path (required — 'file' is an accepted alias; either one alone suffices), content (required), scope, preview?"
                 "delete-file"          "Whole-FILE delete: remove a source file from disk (git-aware — `git rm -f` when tracked, else fs delete) AND reap its carto snippet entries + KG form nodes/edges so deleted symbols stop resolving (no tombstones). Destructive → default is a dry-run preview; pass i-mean-it true to apply. Params: file (required abs path), scope, i-mean-it (apply), keep-on-disk (reap index only — file already removed)"
                 "delete-comment"       "Delete a bounded block of comment-only lines that no form owns (a stranded ;;; heading), addressed by file plus a 1-based INCLUSIVE line range. Guarded: expected-text (the exact lines) or expected-hash (their SHA-256) is required and must match what the file holds, so a range that drifted is refused. Every line must be a comment and nothing else as the Clojure reader sees it; at most 200 lines; the file must lie inside the scope root. PREVIEW BY DEFAULT - only apply? true writes. An orphaned-comments detector finding carries file, line, end-line, text and expected-hash, so it feeds this op directly. Params: file (required), start-line (or line), end-line (default start-line), expected-text | expected-hash, apply?, scope"
                 "edn-edit"             "Comment/format-preserving read+edit of .edn config files (deps.edn/bb.edn/tests.edn) — the .edn path carto otherwise lacks. Params: file (required), edn-op (raw|get|assoc-in|dissoc-in; default raw), key-path (vector of edn-read segments, e.g. [\":aliases\" \":test\" \":extra-deps\" \"foo/bar\"]), new-body (edn value source, assoc-in), preview? (assoc-in/dissoc-in — return new text without writing), start-line/end-line (raw region), scope"
                 "ensure-require"       "Idempotent :require add. Params: file, ns, as, refer"
                 "ns-edit"              "Edit ns form (add/remove/rename require/import/refer). Params: file, op, ns, as, refer, new-ns, new-as, symbol, class, preview?"
                 "structural-search"    "AST-aware code search via pattern match. Params: pattern, paths, file"
                 "structural-grep"      "AST-aware top-level form grep. BOTH patterns are LITERAL (exact equality) unless you pass match-mode 'glob' (*, ?) or 'regex' — a wildcard without match-mode matches nothing. ns-pattern is an EXACT namespace, NOT a prefix as in carto_search: a bare literal ns is resolved through the carto index to only that ns's file(s) (so the walk never touches the whole tree), and its child namespaces need match-mode 'glob' with 'parent.ns.*'. Scope: pass scope|paths|file, else the server cwd's project is used and the result says so via scope-source=derived-from-cwd; a zero-hit result carries a :hint naming every such reason. A :pattern or :query is routed, never ignored: s-expression text runs as structural-search over the same paths, identifier text becomes a name-pattern regex, and the answer's :routed says which. Params: scope, paths, file, form-type, name-pattern, match-mode, arity"
                 "semantic-grep"        "Embedding-ranked carto search via :carto vector backend. NOTE the deliberate difference from carto_search: here ns-pattern is a SUBSTRING filter, not a prefix, and there is no /regex/ or glob mode — the ranking is the embedding, not the pattern. Params: query (required), scope, limit, ns-pattern, form-type, visibility"
                 "try-finally-scan"     "Detect try/finally, suggest with-open rewrites. Params: file"
                 "relocate-plan"        "Plan a cross-repo relocation (prefix-rename functor sigma). Returns a reviewable RelocationManifest (waves, cycles, unclaimed, ignored-referenced, repo-patches) with ZERO writes. Params: from-prefix (required), to-prefix (required), source (scope|path) | source-root, target (scope|path) | target-root, mode (copy)"
                 "ns-dag"               "Namespace-level dependency DAG of a repo, read from ns :require declarations (works on an unscanned repo). Returns layers (topological: layer 0 requires nothing inside the set, a layer-N ns requires only lower layers; a cycle condenses into one layer), cycles (SCCs of size > 1 and self-loops), fan-in, fan-out, ns-count. Read-only. Params: scope | directory (repo), prefix (optional ns prefix filter: keeps the ns itself and everything under prefix.)"
                 "history"              "Git history as data, the carto answer to `git log -- <paths>`, `git log -L`, `git show <sha>` and `git blame` on a range. Asks ONE of: paths (commits that touched them; one path follows renames), file + start-line/end-line (commits that touched that range), qn (commits that touched ONE FORM: carto resolves it to its file and current span, git log -L does the rest), commit (that commit and its files); none = the repo's recent log. Narrow with rev, since, until, author, grep (message, case-insensitive), pickaxe (-S string), limit (default 20, max 500). Answers commits [{sha short date author subject files}], count, truncated?, authors and files ranked by touches. Read-only. Params: scope | directory (repo), paths | files | file, start-line, end-line, qn, commit, rev, since, until, author, grep, pickaxe, limit"
                 "mutants"              "Structural mutants of one source file for mutation testing: each a single-node rewrite (operators flip-comparison, negate-if-test, swap-if-branches, replace-literal, drop-when-body, return-nil, remove-coll-element) with the whole mutated form and file source. Skips ns, comment, quoted data, docstrings, metadata, m/=> and non-:clj reader branches; drops equivalent and unreadable mutants. Read-only: applies nothing. Params: file | ns (+ scope), qn, operators, limit (default 200)"
                 "carto_definition"     "Resolve qn -> definition + callers. Params: qn (ns/name; symbol, query and name are aliases), scope"
                 "carto_callers"        "Incoming :depends-on edges, ONE ROW PER CALL SITE. :count = call sites; :counts {:call-sites :caller-fns :by-root {\"src\" .. \"test\" ..}} (caller-fns = distinct enclosing defs); :namespaces split by top dir. paths [\"src\"] keeps only rows under those paths (relative to the scope root). A zero answer that could not be verified (blind scope, target not indexed, store unreachable) says so instead of claiming coverage. Params: qn, scope, paths, verbose"
                 "carto_callees"        "Outgoing :depends-on edges, one row per call site; same :count/:counts shape as carto_callers. paths keeps callees whose definition file lies under them (relative to the scope root). Params: qn, scope, paths, verbose"
                 "carto_implements"     "Outgoing :implements edges. Params: qn, scope"
                 "carto_implementers"   "Incoming :implements edges (who implements this protocol). Params: qn, scope"
                 "carto_search"         "Tag query over carto snippets. PATTERNS ARE WHOLE-TOKEN BY DEFAULT, NOT SUBSTRING: name-pattern bare = EXACT whole-name equality ('rerank' matches only a form NAMED rerank), '/re/' = regex re-find (the substring escape hatch), '*glob*' = glob. ns-pattern bare = PREFIX ('hive-mcp.memory' hits, plain 'memory' does not), '*glob*' = glob, so '*memory*' is the contains form. Example: {ns-pattern 'hive-carto.cartography', name-pattern '/scope/'}. The mode each pattern was read in is echoed as name-mode/ns-mode, and a zero-hit result names it in :hint. Params: ns-pattern, name-pattern, form-type, visibility, limit, scope (single) | scopes (vec - multi-project OR-search)"
                 "carto_multi_search"   "Multi-scope, multi-modal search - first-class CROSS-PROJECT search that replaces ad-hoc ripgrep sweeps. Fans across :scopes and UNIFIES tag (regex/ns/name/form/vis/lang) + semantic (embedding via :query) + structural (AST :pattern) query models, merging + ranking by [scope qn] with per-mode/per-scope error isolation. The tag mode reads its patterns exactly as carto_search does: name-pattern bare = EXACT, '/re/' = regex, '*glob*' = glob; ns-pattern bare = PREFIX, '*glob*' = glob. Params: scopes (vec) | scope, query (semantic), queries (vec of queries, merged + re-ranked), pattern (structural EDN), ns-pattern, name-pattern, form-type, visibility, lang, modes (override), limit, kg-rank? (caller-count centrality)"
                 "carto_refs"           "Exact-symbol cross-scope body-reference finder. By default answers from stored :depends-on edges (cheap, as fresh as the last scan); :source live runs clj-kondo over the scopes' source instead (independent of stored edges - works on unscanned scopes, but whole-scope work capped at 2 concurrent runs JVM-wide), returning every LITERAL reference to a symbol - aliased (al/foo), :refer'd (foo), and fully-qualified (ns/foo) all resolve and match; unrelated same-named symbols and docstring/comment mentions are excluded; the target's own def sites are kept separate. Each hit carries the enclosing-def :qn + :file + :line + :context. This is the reference-gate primitive (gate deletions via carto, not a raw-rg sweep). A :source selector picks the analyzer: :kg (stored :depends-on edges, default for a symbol), :live (clj-kondo, default for a keyword target), or :both (live for display + a live-vs-stored cross-check whose :only-live surfaces caller defs the KG never got an edge for). Params: qn (target 'my.ns/foo' QUALIFIED preferred, or 'foo'; alias :symbol), scope (single) | scopes (vec - cross-project), source (:live|:kg|:both), limit, context (bool, default true)"
                 "carto_cut_edges"      "Conformal-mapping cut analysis. Params: qns (required), scope"
                 "carto_verify_isomorphism" "Post-refactor call-graph integrity check. Params: pre-graph, changed-files, scope, skip-rescan?"
                 "carto_move_forms"     "Atomic multi-form transfer between namespaces. Params: qns, target-ns, scope, preview?"
                 "carto_update_callers_requires" "Propagate ns extraction to callers' :require. Params: moved-qns, source-ns, target-ns, target-alias, scope, preview?, remove-source-if-unused?"
                 "move-namespace"       "Move a whole namespace file and update project-wide requires/fully-qualified refs. Params: source-ns, target-ns, target-file, scope|directory, preview?"
                 "extract-namespace"    "Extract N forms into new namespace (CartoPatch). Params: source-qns, target-ns, target-file, visibility, alias-mode, scope, preview?"
                 "extract-helper"       "Atomic shared-helper extraction. Params: target-ns, target-file, helper-body, caller-rewrites [{qn file new-body}], delete-qns [{qn file}], require-as, scope, mode (preview|apply), preview?"
                 "rename-symbol"        "Rename symbol across all callers (CartoPatch). Params: qn, new-name, scope, preview?, min-confidence (foreign tier: rename sites graded from it up, default 0.9; the rest come back as left-alone)"
                 "prune-requires"       "Remove unused requires from file. Params: file, scope, preview?"
                 "tidy"                 "goimports-for-Clojure: remove clj-kondo :unused-namespace requires, prune :unused-referred-var symbols, and sort the :require vector alphabetically. clj-kondo is the oracle (not hand-rolled scanning). Routes the mutation through :file/write (requester :carto-tidy) so carto re-indexes. Params: file (required abs .clj/.cljc/.cljs), scope, keep (vec of ns strings never removed — waiver for requiring-resolve/dynamic-dispatch callers), preview? (render the patch without writing)"
                 "suggest-extraction"   "Propose N forms to extract from an overgrown ns. Params: ns (required), scope, clusterer (:type key), scorer, ranker, namer, limit, min-size, max-size"
                 "kg-rewrite-paths"     "Sed-like rewrite of KG file-path prefixes (disc entities + memory-entry file: tags). Survives $HOME / username / reformat changes without deletion. Params: from (required), to (required), scope (required), dry-run?, entry-limit"
                 "recipe"               "Run a refactoring recipe: scan->classify->suggest. Params: recipe (required), file, paths, min-confidence"
                 "recipe-list"          "List available refactoring recipes."
                 "patterns-list"        "List the saved pattern library — named house rules (SOLID smells, DIP violations, swallowed errors) the codebase can answer about itself. Each entry: key, name, description, kind (:structural | :detector), tags."
                 "patterns-run"         "Run one saved pattern. Params: pattern-key (required, from patterns-list), scope, limit. Returns :count (full) plus :hits; a structural rule also reports how many hits were :excluded as pattern DEFINITIONS. REPL parity: (q/pattern :silent-catch)."
                 "ask"                  "One question, modality auto-picked: a saved-pattern keyword, an s-expression template, a ns/name, or prose. Returns the answer AND the :modality chosen, so a mis-route is visible rather than looking like an empty result. Params: question (required), scope, limit."
                 "understand"           "Definition, callers, callees, protocols, blast radius and observed runtime behaviour for one qn. Params: qn (required), scope, sample (EDN vector of argument vectors — supplying it INVOKES the fn once per entry; omitting it invokes nothing)."
                 "formula"              "Plan and certify a blueprint formula; preview by default, apply only after required tier/facets pass. Explicit: formula/mode strings, bindings/facts as EDN source strings. Rule select: smell as EDN source string, threshold. required-facets is an EDN set string. Params: scope, preview?, apply?, required-tier, verification. Authoring: action list|get|add; add takes edn (entry source), registers it unproven and writes .carto/formulas-pending/<id>.edn for review."
                 "candidate-preview"    "Proof-carrying candidate search. Accepts goal/config as maps or safe EDN; returns at least three Pareto candidates plus one materialized, verified, sealed preview. Preview-only: apply/commit/merge are refused. Params: goal, config (or content {:goal ... :config ...})."
                 "refactor-tx"          "Atomic multi-op edit: compose write-form/insert-form/delete-form/create-file/add-require/remove-require/alias-def/insert-declare into one transaction. Snapshot rollback on any failure + KG isomorphism verify. Text ops :raw-splice (file, new-text, line-range | byte-range | flat start/end line/col/byte), :find-replace (file, find, replace, expect) and :coll-insert (file, name|qn, element, coll-path, index) run as their own transaction, never mixed with structural ops: each op's coordinates address the bytes the earlier ops of the tx left; one ActionCommit covers every file; a plan failure writes nothing. Params: ops (vec of {:op kw, ...}, required), scope, preview?"
                 "rewrite"              "Declarative match-rewrite DSL (U1.3). Walks AST, finds pattern matches, substitutes captures into template, applies as CartoPatch. Params: pattern (Clojure source text, ?vars+_; #(...) matches only a fn literal), to (Clojure source text, same ?vars; its syntax decides what is emitted), in-file (glob) | paths (vec), ns-in/ns-not-in (sets), ensure-require (vec of {:ns :as}), scope, preview?. The template's own literals print as VALUES: numbers in canonical form (0x1F -> 31, 1e3 -> 1000.0), a namespaced map as a plain qualified map, map/set entries in hash order, comments dropped, a multi-line string with \\n escapes; captured text is spliced verbatim. A replacement that would nest #() or does not read back as Clojure is refused."
                 "carto_transform"      "Apply a vendored clojure-lsp rewrite-clj micro-refactor at a cursor position. Point :line/:col at the form to transform. Transforms: thread-first, thread-last, thread-first-all, thread-last-all, unwind-thread, unwind-all, cycle-if, drag-forward, drag-backward, cycle-coll. Pure rewrite-clj (no clojure-lsp runtime); the positional {:range :new-text} edit is spliced in and the carto :file/write event re-indexes. Params: file (abs path), line, col (1-indexed cursor), transform (name), preview? (compute without writing)"
                 "raw-splice"           "Diagnose or repair malformed Clojure source without reader preconditions. Diagnosis needs only file. Repair accepts line-range or byte-range (or flat start/end line/col/byte fields) plus new-text. Preview is the default; apply requires apply? true and journals a snapshot-backed ActionCommit before immediate reindex. files (instead of file: a vector of paths, or one glob relative to scope) applies the SAME range + new-text to every file in ONE call as ONE transaction: one ActionCommit (one action_undo restores all), one index pass; every file is planned first and any failing file refuses the whole call, naming each, nothing written. Answers per-file rows plus :summary {files files-changed applied? refused}. file and files together is refused."
                 "find-replace"         "Exact-text find and replace in ONE source file of ANY language (no regex, no reader): the edit for text a structural editor cannot address. expect (default 1) must equal the number of non-overlapping matches of find; zero or a different count is refused naming the count and the lines, nothing written. Preview by default; apply? true (or preview? false) writes through raw-splice: file lock, hash guard against the planning read, the language tier's verdict, a journaled ActionCommit and the file's reindex. Params: file (absolute, or relative to scope's root) OR files (a vector of paths, or one glob relative to scope: the same find/replace/expect on every file as ONE transaction, one ActionCommit, one undo, one index pass; any file whose count is not expect refuses the whole call, naming each, nothing written; per-file rows plus :summary), find (required), replace (required; empty deletes), expect, scope, apply?"
                 "coll-insert"          "Append (or insert at index) ONE element to a vector/set/map literal inside a named top-level form, without retyping the form. The form is qn (ns/name) or file + name; the literal is the form's VALUE (docstring and metadata skipped) reached by coll-path, a vector of map keys as source text (\":aliases\") or integer indices. element is source text: one form, or a key and a value for a map. A one-per-line literal gets the new element on its own line at the same indent. The edited source is re-read and must hold exactly one more element. Preview by default; apply? true writes through raw-splice (journal + reindex). Params: qn | file + name, coll-path, element (required), index (0-based, default append), scope, apply?"
                 "speculate-branches"   "Speculative Branch Execution (U2.1). Try N candidate patches, score each via probes (snapshot->apply->probe->ALWAYS rollback), pick winner, optionally commit atomically. Params: branches (vec of {:id :ops [:label]}, required), probes ([kw...], default [:probe/syntax-ok :probe/kg-iso :probe/files-changed :probe/lines-delta]), weights ({kw num}), allow-failures? (bool), scope, apply? (commit winner), preview?"
                 "contract-density"     "The abstention map - the mallification work queue for a scope. By default scans only deps.edn :paths, excluding alias :extra-paths (test/dev harnesses); include-extra-paths? true opts into the wider Carto roots. Explicit paths always win. Reports contract density (share carrying a malli m/=> function-schema satellite) and returns uncontracted forms ranked by blocking score (1 + KG caller-count; unobserved caller layers rank last, never as zero). Params: scope (project-id or abs path) | paths, include-extra-paths? (default false), limit (queue cap, default 20), with-callers? (default true)"
                 "mallify"              "Drive the contract-derivation loop over a scope's abstention queue: select the strongest blockers, exercise them under a named workload STRATEGY so their argument/return values are observed, provide a malli function schema from those values (malli.provider), and plan each install as a law-gated, invertible install-contract Action. PREVIEW BY DEFAULT - apply? true applies AND KEEPS the patches, retaining each inverse in the response, then reloads the touched files. An inferred contract is a HYPOTHESIS: it carries :inferred-runtime provenance, which caps the certificate tier below a hand-declared one. A verdict that compiled no patch is reported as refused (:mallify/no-patch), never as a planned install. Params: scope | paths | qns (explicit targets win over the queue), top (default 5), strategy (default \"none\" - invokes nothing, so targets abstain and only selection + purity gating are reported; the response lists registered strategies), apply?, reload?"
                 "carto_detect_list"    "List registered carto detectors. No params."
                 "carto_detect"         "Run a registered carto detector. Params: detector (required), scope, limit, min-confidence, rank_by (confidence | score; defaults to the detector's ranking key). For action-coverage/http-routes, pass qn of the Pedestal mount and paths relative to the checkout."
                 "refactor-queue"       "Hotspot to ready refactor in one read-only call: the top limit (default 5, max 10) :hotspot rows of a scope by score, each planned through formula then action_plan PLAN-ONLY. Each row: rank, qn, file, line, score, worst, status (ok | rejected | incomplete | refused | error | timeout | skipped), formula, verb, verdict-id, op-count, law-ok?, files-touched, or reason. Rows are held to the scope's own source roots; one failing row never fails another. Writes nothing and never commits; redeem a row with action_commit verdict-id=<id>. Params: scope, limit, deadline-ms (default 60000, max 110000; rows not reached are skipped), plannable (true keeps only rows carrying a formula smell). :partial true when the hotspot detector run was budget-truncated."
                 "carto_coverage"       "Verify-ladder coverage gradient for a scope: public defns per rung (1 structural, 2 malli, 3 typed, 5 proof) with :pct and the datalog :query stating the aggregation. Read-only. Params: scope"
                 "datalog"              "Read-only Datalog over the :carto codebase-graph slot (Datalevin, 730k+ KG edges). Query the code map AS DATA - callers/callees/implements/forms by attribute. Params: datalog (EDN string | vector | map, required; also accepts :query / :datalog_query), inputs (extra Datalog inputs), limit (default 1000). Mutating syntax (:db/add, :db/retract, :db.fn/*) rejected; as-of REJECTED (carto is non-temporal - use kg/datalog for bitemporal). REPL parity: hive-carto.cartography.query.datalog/query-carto-datalog."
                 "q"                    "Alias for datalog (short verb). Same params + read-only gate."
                 "run-tests"            "Hot in-process test runner: inject the project's test/dev :extra-paths onto the live classloader, (re)load + run clojure.test with the report captured, return a summary {:test :pass :fail :error} + :passed?. Params: namespace (single test ns — project derived from its first segment) | dir (test root — runs all *-test nses), scope (project-id/abs path), preview? (inject + list targets without running)."
                 "scaffold-test"        "Write a hive-test skeleton for a source namespace: the test ns and file come from the src->test naming convention, one test per public fn. Modes: trifecta (default, deftrifecta), facets (deftest-facets, golden facet first), a-la-carte (deftest-golden + defprop-total + deftest-mutations). Refuses to overwrite an existing test file. Params: ns (source ns) | qn (ns/fn, just that fn), mode, scope|directory (required), preview? (return the text, write nothing)."
                 "action_plan"          "Action Algebra - plan a semantic refactor. Resolves ctx from carto, runs the stratification law gate + compiles a CartoPatch, caches the verdict as a verdict-id (capability token), returns consequence-as-data BEFORE commit. Params: verb (make-pure|move-form|extract-effect-to-boundary|rename-symbol|inline-form|let-ok->fsm-pipeline|extract-stage|split-rebound-symbol|infer-coeffects-map|pipeline-stage-vector|refactor-pipeline-red-green), qn (required), proposed (rewritten form body), scope, target-file (move-form dest), new-name (rename), boundary-ns + boundary-body + effects (extract-effect-to-boundary), stage-name, symbol + helper-name, stage-prefix"
                 "action_commit"        "Action Algebra - commit a planned verdict. Compare-and-swap: refuses if the form drifted since plan; idempotent (re-commit returns the same commit-id); applies the patch + appends an ActionCommit to the durable undo-log. Params: verdict-id (required)"
                 "action_undo"          "Action Algebra - undo the HEAD ActionCommit (inverse patch, snapshot fallback): restores byte-exact + moves HEAD to parent. Params: scope"
                 "action_log"           "Action Algebra - the durable ActionCommit DAG (cross-session undo history). Params: scope"
                 "action_head"          "Action Algebra - current HEAD ActionCommit. No params."
                 "action_redo_branches" "Action Algebra - list the reverted children of HEAD (the divergent redo options, newest first). Read-only navigator over the undo-tree; empty branches = nothing to redo. Params: scope"
                 "action_redo_to"       "Action Algebra - re-apply a SPECIFIC reverted child of HEAD (explicit divergence selector), advancing HEAD to it. A non-candidate is rejected with the live option set. Params: commit-id (required), scope"
                 "action_checkout"      "Action Algebra - reconstruct the workspace at a commit: undo back (ancestor), replay forward (descendant), or walk the merge-base + replay forward (off-branch divergent line). Only genuinely disjoint histories stay off-branch. Params: commit-id (required), scope"}})

;; =============================================================================
;; Command Dispatch
;; =============================================================================

(declare handle-multi)

(def ^:private handlers
  {"multi"                         #'handle-multi
   "auto"                          #'auto/handle-auto
   "scan"                          #'core/handle-scan
   "scan-polyglot"                 #'polyglot/handle-scan-polyglot
   "status"                        #'core/handle-status
   "cancel"                        #'core/handle-cancel
   "reset-scope"                   #'core/handle-reset-scope
   "guard-status"                  #'guard-cmd/handle-guard-status
   "guard-release"                 #'guard-cmd/handle-guard-release
   "ns"                            #'core/handle-ns
   "fn"                            #'core/handle-fn
   "impact"                        #'core/handle-impact
   "impact-tests"                  #'impact-tests/handle-impact-tests
   "stale"                         #'core/handle-stale
   "schema"                        #'schema-cmd/handle-schema
   "types"                         #'types-cmd/handle-types
   "sync"                          #'core/handle-sync
   "carto-editing-status"          #'core/handle-carto-editing-status
   "read-form"                     #'form-ops/handle-read-form
   "read-file"                     #'read-file/handle-read-file
   "write-form"                    #'form-ops/handle-write-form
   "insert-form"                   #'form-ops/handle-insert-form
   "delete-form"                   #'form-ops/handle-delete-form
   "create-file"                   #'form-ops/handle-create-file
   "delete-file"                   #'form-ops/handle-delete-file
   "delete-comment"                #'comment-ops/handle-delete-comment
   "edn-edit"                      #'edn-ops/handle-edn-edit
   "ensure-require"                #'structural/handle-ensure-require
   "ns-edit"                       #'structural/handle-ns-edit
   "structural-search"             #'structural/handle-structural-search
   "structural-grep"               #'structural/handle-structural-grep
   "semantic-grep"                 #'semantic-grep/handle-semantic-grep
   "try-finally-scan"              #'structural/handle-try-finally-scan
   "relocate-plan"                 #'relocate/handle-relocate-plan
   "ns-dag"                        #'ns-dag/handle-ns-dag
   "history"                       #'history/handle-history
   "mutants"                       #'mutants/handle-mutants
   "carto_definition"              #'kg-queries/handle-carto-definition
   "carto_callers"                 #'kg-queries/handle-carto-callers
   "carto_callees"                 #'kg-queries/handle-carto-callees
   "carto_implements"              #'kg-queries/handle-carto-implements
   "carto_implementers"            #'kg-queries/handle-carto-implementers
   "carto_search"                  #'kg-queries/handle-carto-search
   "carto_multi_search"            #'multi-search/handle-multi-search
   "carto_refs"                    #'refs/handle-carto-refs
   "carto_transform"               #'transform/handle-carto-transform
   "raw-splice"                    #'files-fanout/handle-raw-splice
   "find-replace"                  #'files-fanout/handle-find-replace
   "coll-insert"                   #'coll-insert/handle-coll-insert
   "carto_cut_edges"               #'kg-queries/handle-carto-cut-edges
   "carto_verify_isomorphism"      #'kg-queries/handle-carto-verify-isomorphism
   "carto_verify_emit-types"       #'form-ops/handle-emit-types
   "carto_move_forms"              #'composites/handle-carto-move-forms
   "carto_update_callers_requires" #'composites/handle-carto-update-callers
   "move-namespace"                #'composites/handle-move-namespace
   "extract-namespace"             #'composites/handle-extract-namespace
   "extract-helper"                #'extract-helper/handle-extract-helper
   "rename-symbol"                 #'composites/handle-rename-symbol
   "prune-requires"                #'composites/handle-prune-requires
   "suggest-extraction"            #'composites/handle-suggest-extraction
   "kg-rewrite-paths"              #'composites/handle-kg-rewrite-paths
   "recipe"                        #'recipes/handle-recipe
   "recipe-list"                   #'recipes/handle-recipe-list
   "patterns-list"                 #'patterns/handle-patterns-list
   "ask"                           #'ask-handler/handle-ask
   "understand"                    #'ask-handler/handle-understand
   "patterns-run"                  #'patterns/handle-patterns-run
   "formula"                       #'formulas/handle-formula
   "candidate-preview"             #'candidate-preview/handle-candidate-preview
   "refactor-tx"                   #'refactor-tx/handle-refactor-tx
   "rewrite"                       #'rewrite/handle-rewrite
   "speculate-branches"            #'speculate/handle-speculate-branches
   "carto_detect_list"             #'detectors/handle-carto-detect-list
   "carto_detect"                  #'detectors/handle-carto-detect
   "carto_coverage"                #'detectors/handle-carto-coverage
   "refactor-queue"                #'refactor-queue/handle-refactor-queue
   "datalog"                       #'datalog-carto/handle-carto-datalog
   "q"                             #'datalog-carto/handle-carto-q
   "run-tests"                     #'test-ops/handle-run-tests
   "scaffold-test"                 #'test-scaffold/handle-scaffold-test
   "action_plan"                   #'action/handle-action-plan
   "action_commit"                 #'action/handle-action-commit
   "action_undo"                   #'action/handle-action-undo
   "action_log"                    #'action/handle-action-log
   "action_head"                   #'action/handle-action-head
   "action_redo_branches"          #'action/handle-action-redo-branches
   "action_redo_to"                #'action/handle-action-redo-to
   "action_checkout"               #'action/handle-action-checkout
   "tidy"                          #'tidy/handle-tidy
   "contract-density"              #'contract-density/handle-contract-density
   "mallify"                       #'mallify/handle-mallify
   "fixture-open"                  #'fixture/handle-fixture-open
   "fixture-drift"                 #'fixture/handle-fixture-drift
   "fixture-reset"                 #'fixture/handle-fixture-reset
   "fixture-close"                 #'fixture/handle-fixture-close
   "fixture-list"                  #'fixture/handle-fixture-list
   "worktree-enter"                #'worktree-cmd/handle-worktree-enter
   "worktree-list"                 #'worktree-cmd/handle-worktree-list
   "worktree-leave"                #'worktree-cmd/handle-worktree-leave
   "worktree-reap"                 #'worktree-cmd/handle-worktree-reap})

(def ^:private handler-index
  "Canonical normalized-path -> handler-key index (collision-checked at load)."
  (cmd-resolve/build-index (keys handlers)))

(def ^:dynamic *handler-of*
  "Handler port of the dispatch boundary: (fn [canonical]) -> the handler that
   serves that canonical command. Defaults to the `handlers` table; a test
   binds it to drive `handle-codebase-map`'s boundary (guards, receipt,
   timeout) with a stub handler."
  (fn [canonical] (get handlers canonical)))

(def ^:private qn-field-groups
  "Qualified-name fields decoded at the one public carto boundary. Each group
   lists aliases in handler precedence order. Short anchors stay enabled only
   where existing handlers explicitly support them. `carto_refs` also accepts
   an unqualified symbol by contract.

   insert-form decodes EVERY anchor key, one group per key, in the handler's
   own precedence (`form-insert/anchor-keys`): the handler refuses anchor
   keys that name different forms, so each must reach it decoded, and the
   first key it reads is the first one decoded here."
  {"fn"                [{:keys [:qn :function]}]
   "impact"            [{:keys [:qn :function]}]
   "read-form"         [{:keys [:qn :function]}]
   "write-form"        [{:keys [:qn :function] :allow-short? true}]
   "insert-form"       (mapv (fn [k] {:keys [k] :allow-short? true}) form-insert/anchor-keys)
   "delete-form"       [{:keys [:qn :function]}]
   "carto_definition"  [{:keys [:qn :function]}]
   "carto_callers"     [{:keys [:qn :function]}]
   "carto_callees"     [{:keys [:qn :function]}]
   "carto_implements"  [{:keys [:qn :function]}]
   "carto_implementers" [{:keys [:qn :function]}]
   "carto_refs"        [{:keys [:qn :symbol] :allow-short? true}]
   "rename-symbol"     [{:keys [:qn :function]}]
   "action_plan"       [{:keys [:qn]}]})

(defn- coerce-command-qns
  "Decode every effective qn/anchor field for `canonical`. Returns a typed
   Result containing rewritten params or a :carto/invalid-qn error. Missing
   values pass through so each handler keeps its command-specific help text.
   Before/after take qualified names, never the source text of a form."
  [canonical params]
  (reduce
   (fn [result {:keys [keys allow-short?]}]
     (if (r/err? result)
       (reduced result)
       (let [params (:ok result)
             field  (some (fn [k] (when (some? (get params k)) k)) keys)]
         (if-not field
           result
           (let [coerced (coerce-qn (get params field)
                                    {:allow-short? allow-short?})]
             (if (r/err? coerced)
               (update coerced :error
                       (fn [error]
                         (let [with-field (assoc error :command canonical :field field)]
                           (if (and (= canonical "insert-form")
                                    (#{:before :after} field))
                             (assoc with-field :message
                                    (str "Invalid " (name field)
                                         ": before/after take a qualified name like ns/name or ns/name::dispatch, not form text. "
                                         (:message error)))
                             with-field))))
               (r/ok (assoc params field (:ok coerced)))))))))
   (r/ok params)
   (get qn-field-groups canonical [])))

(def ^:private command-names
  "Every command the dispatcher accepts, sorted. Derived from `handlers` plus
   the two names resolved before the handler lookup (`describe`, `help`) — the
   single source for the help listing and the tool-schema :enum."
  (vec (sort (into #{"describe" "help"} (keys handlers)))))

(def ^:private help-payload
  "The `help` response: prose from `help-text`, command listing derived from
   `command-names`. :undocumented names the commands `:usage` has no prose for
   - drift that is visible in the response instead of silent."
  (assoc help-text
         :commands     command-names
         :undocumented (into [] (remove (set (keys (:usage help-text)))) command-names)))

(defn- scope-start
  "Where scope derivation starts for `params`: {:start-dir :from-file?}.
   :start-dir is :directory, else the parent of :file / :file_path /
   :file-path, else the server cwd; :from-file? is true when the file
   supplied it."
  [{:keys [directory file] :as params}]
  (let [file*    (or file (:file_path params) (:file-path params))
        file-dir (when (and file* (not (str/blank? (str file*))))
                   (some-> (java.io.File. ^String (str file*)) .getAbsoluteFile .getParent))]
    {:start-dir  (or directory file-dir (System/getProperty "user.dir"))
     :from-file? (and (not directory) (some? file-dir))}))

(defn- project-pid
  "`pid` when it names a project; nil for nil or \"global\"."
  [pid]
  (when (and pid (not= pid "global")) pid))

(defn- strict-refusal
  "nil, after a WARN that :strict? refused the walk-up from `start-dir`."
  [start-dir]
  (log/warn "carto: :strict? set, no .hive-project.edn at"
            start-dir
            "— refusing walk-up. Pass :scope explicitly.")
  nil)

(defn- walked-up-pid
  "The ancestor project-id above `start-dir`, or nil. WARNs when it answers
   for a :directory start (`from-file?` false)."
  [start-dir from-file?]
  (when-let [pid (project-pid (carto-scope/ancestor-project-id start-dir))]
    (when-not from-file?
      (log/warn "carto: :directory" start-dir
                "has no .hive-project.edn — walked up to ancestor"
                "project-id" (str "'" pid "'.")
                "Pass :scope explicitly or :strict? true to disable walk-up."))
    pid))

(defn- derive-scope-from-cwd
  "Project-id for `params` when the caller named no :scope, else nil.

   Starts at :directory, else the parent of :file / :file_path / :file-path,
   else the server cwd (`scope-start`). A .hive-project.edn in that directory
   answers; otherwise the ancestor walk-up answers, WARNing for a :directory
   start. :strict? true refuses the walk-up with a WARN. A \"global\"
   project-id never answers."
  [{:keys [strict?] :as params}]
  (let [{:keys [start-dir from-file?]} (scope-start params)]
    (when-not (str/blank? start-dir)
      (or (project-pid (carto-scope/direct-project-id start-dir))
          (if strict?
            (strict-refusal start-dir)
            (walked-up-pid start-dir from-file?))))))

(defn- directory-root
  "Scope value for an explicit :directory: the nearest root containing it,
   the deeper of the linked worktree root and the nearest manifest root;
   the directory itself, canonicalized, when neither exists, so a
   manifest-less path indexes under its own key and never falls through to
   the server's cwd. nil for a blank directory."
  [directory]
  (when (and directory (not (str/blank? (str directory))))
    (let [w (wt/nearest-worktree-root directory)
          m (carto-scope/ancestor-project-dir directory)]
      (or (if (and w m)
            (if (wt/under? w m) m w)
            (or w m))
          (r/rescue nil
            (.getCanonicalPath (java.io.File. ^String (str directory))))
          (str directory)))))

(defn- caller-root
  "Scope for the caller's working directory `cwd`: the nearest root containing
   it (`directory-root`), but only when some worktree or project manifest
   actually contains it. A cwd under no project answers nil, so resolution
   falls back to the server cwd rather than indexing a bare directory."
  [cwd]
  (when (or (wt/nearest-worktree-root cwd)
            (carto-scope/ancestor-project-dir cwd))
    (directory-root cwd)))

(def ^:dynamic *scope-ports*
  "The filesystem ports `scope-source/resolve-scope` asks. Rebound by tests to
   plain data fns, so the resolution order is checked without a disk. Vars,
   not fn values, so a reload of a resolver takes effect."
  {:directory-root #'directory-root
   :file-scope     #'derive-scope-from-cwd
   :caller-root    #'caller-root
   :server-scope   #'derive-scope-from-cwd})

(defn- enrich-params-scope
  "Stamp :scope-source and, when the caller named no :scope / :scopes, a
   derived :scope, in the order `scope-source/resolve-scope` documents:
   explicit :scope / :scopes / :directory / :file, then the MCP caller's cwd
   (:_caller_cwd injected by the boundary, or working_directory), then the
   server cwd. :scope-source is :explicit, :caller-cwd or :server-cwd, so a
   handler can report that the scope it searched was guessed. An explicit
   absolute-path :scope / :scopes entry is respelled canonically (symlinks
   resolved), never otherwise overwritten."
  [{:keys [scope scopes] :as params}]
  (let [{resolved :scope source :scope-source}
        (scope-source/resolve-scope params *scope-ports*)
        params (cond-> (assoc params :scope-source source)
                 (string? scope)      (update :scope scope-path/canonical-scope)
                 (sequential? scopes) (update :scopes #(mapv scope-path/canonical-scope %)))]
    (if (or scope (seq scopes) (nil? resolved))
      params
      (do (log/debug "carto: derived :scope from" source "->" resolved)
          (assoc params :scope resolved)))))

(def ^:private index-commands
  "Commands that write a scope-wide carto index (snippets + KG edges)."
  #{"scan" "scan-polyglot" "auto" "sync"})

(def ^:private scope-optional-commands
  "Commands that must NOT receive a cwd-derived :scope.

   Two reasons, one rule. `datalog`/`q` query the single shared cross-project
   :carto slot, so enriching them would silently narrow a whole-graph query to
   the server's working directory. `multi` re-dispatches its ops through this
   same boundary, so a derived scope it inherited would be laundered into every
   op — including a write, whose explicit-scope guard would then be satisfied by
   a scope the caller never named. Both filter ONLY on an explicit caller
   :scope; a batched op is enriched per-op, exactly as a lone op is."
  #{"datalog" "q" "multi"})

(def ^:private write-commands
  "Commands that mutate files on disk. They resolve their paths against the
   scope's project root, so a cwd-derived scope would aim them at the MCP
   server's working directory instead of the caller's project."
  #{"write-form" "insert-form" "delete-form" "create-file" "delete-file"
    "delete-comment" "scaffold-test" "find-replace" "coll-insert"
    "edn-edit" "ensure-require" "ns-edit" "carto_transform"
    "carto_move_forms" "carto_update_callers_requires" "move-namespace"
    "extract-namespace" "extract-helper" "rename-symbol" "prune-requires" "tidy"
    "recipe" "formula" "refactor-tx" "rewrite" "speculate-branches"
    "action_commit" "action_undo" "action_redo_to" "action_checkout"})

(defn- source-changing?
  "True for a command that can change files: the `write-commands`, the two
   that write without requiring an explicit scope, and `carto_verify_emit-types`,
   which writes a clj-kondo imports config under the scope's root."
  [canonical]
  (or (contains? write-commands canonical)
      (contains? #{"raw-splice" "mallify" "carto_verify_emit-types"} canonical)))

(defn- explicit-scope?
  "True when params carry a caller scope signal: non-blank :scope,
   non-empty :scopes, or non-blank :directory."
  [{:keys [scope scopes directory]}]
  (boolean (or (and (string? scope) (not (str/blank? scope)))
               (seq scopes)
               (and (string? directory) (not (str/blank? directory))))))

(def ^:private default-timeout-ms
  "Default wall-clock budget (ms) for a SYNCHRONOUS carto command. Bounds a
   runaway handler (pathological AST walk, blocked sidecar round-trip) so a
   carto call fails loud instead of hanging the caller. Index commands
   (scan/auto/sync) dispatch async and return well within this. Override per
   call via :timeout-ms (ms) or :timeout (seconds); pass 0 to opt out."
  120000)

(defonce ^:private handler-io-executor
  (delay (pool/io-executor {:name "carto-tool-handler"})))

(defn- resolve-timeout-ms
  "Caller timeout budget in ms, or nil for unbounded (opt-out).
   Priority: :timeout-ms (ms) > :timeout (seconds) > default-timeout-ms.
   A non-positive value means 'no timeout' -> nil."
  [{:keys [timeout-ms timeout]}]
  (let [ms (cond
             (number? timeout-ms) (long timeout-ms)
             (number? timeout)    (long (* 1000 (double timeout)))
             :else                default-timeout-ms)]
    (when (pos? ms) ms)))

(defn- timeout-error-result
  "Loud error-result for a carto command that blew its time budget."
  [canonical timeout-ms]
  (error-result
   (str canonical " timed out after " (format "%.1f" (/ timeout-ms 1000.0))
        "s. Carto commands are time-bounded so a runaway call can't hang the "
        "caller. Extend with :timeout <seconds> (or :timeout-ms <ms>); disable "
        "with :timeout 0. A hang often means a large or unscanned scope — run "
        "'carto scan :scope <s>' (async) first, or narrow with :paths / :file.")))

(defn- relocate-source-scope
  "The source root a relocate-plan call names, when it is a string."
  [canonical {:keys [source source-root]}]
  (when (= "relocate-plan" canonical)
    (let [root (or source-root source)]
      (when (string? root) root))))

(defn- occupant-scope
  "The scope a call names: the relocate source, else :scope, else :directory,
   else the joined :scopes."
  [canonical {:keys [scope directory scopes] :as params}]
  (or (relocate-source-scope canonical params)
      (when (string? scope) scope)
      (when (string? directory) directory)
      (when (seq scopes) (str/join "," (map str scopes)))))

(defn- call-occupant
  "The admission occupant record for one call: command, the scope it names
   (:scope, else :directory, else the joined :scopes) and the calling agent
   when the boundary bound one."
  [canonical params]
  (let [scope (occupant-scope canonical params)]
    (cond-> {:command canonical :started-at (System/currentTimeMillis)}
      scope                        (assoc :scope scope)
      operation-events/*actor-id*  (assoc :caller operation-events/*actor-id*))))

(def ^:private receipt-commands
  "Write commands whose call carries a call-local write receipt
   (`edit-progress/*receipt*`): a call that ends before its handler answers
   is answered from it, so a landed write is never reported as timed out."
  #{"raw-splice" "find-replace" "coll-insert" "write-form" "insert-form" "delete-form"})

(defn- edit-receipt-answer
  "Render the call-local RECEIPT of COMMAND, dereferenced once, as the answer
   to a call that ended before its handler answered; see
   `edit-outcome/receipt-answer` for what each receipt state means."
  [command receipt fallback-error]
  (text-result
   (edit-outcome/receipt-answer command (some-> receipt deref) fallback-error)))

(defonce ^:private metrics-record
  ^{:doc "Deref: `hive-ttracking.metrics/record!` or nil when that namespace is
          absent. Required once; later derefs re-check with a plain `resolve`,
          so a port mounted after first use is still picked up."}
  (let [d (delay (try (requiring-resolve 'hive-ttracking.metrics/record!)
                      (catch Throwable _ nil)))]
    (reify clojure.lang.IDeref
      (deref [_] (or @d (resolve 'hive-ttracking.metrics/record!))))))

(defn timed-command
  "Run `thunk` (one dispatched carto command) and record its wall time as
   `[:carto/query canonical]` through the late-bound hive-ttracking metrics
   port. `canonical` is a resolved handler key, so the label set is closed.
   Outcome :error when the thunk throws (rethrown) or answers an MCP
   `:isError` result. Returns the thunk's value. Recording never throws."
  [canonical thunk]
  (let [start (System/nanoTime)
        rec   (fn [outcome]
                (when-let [f @metrics-record]
                  (try (f [:carto/query canonical] (- (System/nanoTime) start) outcome)
                       (catch Throwable _ nil))))
        v     (try (thunk)
                   (catch Throwable t (rec :error) (throw t)))]
    (rec (if (and (map? v) (:isError v)) :error :ok))
    v))

(defn- admit-call
  "Result of admitting `canonical` on `params` to its admission lane: ok of
   the admission ticket, or err :carto/admission-rejected carrying the
   refusal as :answer."
  [canonical params]
  (let [admitted (admission/admit! (admission/lane-of canonical params)
                                   (call-occupant canonical params))]
    (if (:rejected admitted)
      (do (log/warn "carto" canonical "rejected by admission:"
                    (select-keys admitted [:lane :rejected :running :waiting]))
          (r/err :carto/admission-rejected
                 {:answer (error-result (admission/rejection-message canonical admitted))}))
      (r/ok admitted))))

(defn- call-context
  "Context of one admitted call: {:canonical :admitted :release! :lane :token
   :outer :receipt :holder-ctx}. :token is the call's own cancel token, :outer
   the enclosing calls' tokens; a receipt command reuses the bound receipt or
   mints one; :holder-ctx names the command (and caller) for file locks."
  [canonical admitted]
  (let [{:keys [token outer]} (admission/call-tokens)]
    {:canonical  canonical
     :admitted   admitted
     :release!   (:release admitted)
     :lane       (:lane admitted)
     :token      token
     :outer      outer
     :receipt    (when (receipt-commands canonical)
                   (or edit-progress/*receipt* (atom nil)))
     :holder-ctx {:op         (str canonical
                                   (when operation-events/*actor-id*
                                     (str " by " operation-events/*actor-id*)))
                  :abandoned? (fn [] (admission/token-cancelled? token outer))}}))

(defn- call-work
  "Thunk running `handler` on `params` under the call's admission, cancel,
   lock-holder, receipt and budget bindings. Releases the admission permit
   when the handler returns or throws."
  [{:keys [lane token outer holder-ctx receipt release!]} handler params timeout-ms]
  (fn []
    (binding [admission/*admitted* lane
              admission/*cancel-token* token
              admission/*outer-cancel-tokens* outer
              sl/*holder-context* holder-ctx
              edit-progress/*receipt* receipt
              edit-progress/*call-timeout-ms* timeout-ms]
      (try (handler params)
           (finally (release!))))))

(defn- timed-out-answer
  "Answer of a call that ran past `timeout-ms`: cancels its token, stamps its
   occupant timed out, then answers from its receipt when it has one, else
   the loud timeout error. The permit stays held until the work returns."
  [{:keys [canonical token lane admitted receipt]} timeout-ms]
  (admission/cancel! token)
  (admission/record-timeout! lane (:occupant-id admitted))
  (log/warn "carto" canonical "timed out after" timeout-ms "ms")
  (if receipt
    (edit-receipt-answer canonical receipt (str canonical " timed out"))
    (timeout-error-result canonical timeout-ms)))

(defn- failed-answer
  "Answer of a bounded call whose handler failed with `message`: releases the
   permit, then answers from the receipt when there is one, else
   '<canonical> failed: <message>'."
  [{:keys [canonical release! receipt]} message]
  (release!)
  (log/error "carto" canonical "failed:" message)
  (let [failure (str canonical " failed: " message)]
    (if receipt
      (edit-receipt-answer canonical receipt failure)
      (error-result failure))))

(defn- run-bounded
  "Answer of `work` run in a hive-weave safe-future on the handler IO
   executor, bounded by `timeout-ms`: the work's value, `timed-out-answer`,
   or `failed-answer`."
  [ctx work timeout-ms]
  (let [res (safe/safe-future-call
             {:timeout-ms timeout-ms :name (str "carto " (:canonical ctx))
              :pool @handler-io-executor} work)]
    (cond
      (r/ok? res)                     (:ok res)
      (= :weave/timeout (:error res)) (timed-out-answer ctx timeout-ms)
      :else                           (failed-answer ctx (:message res)))))

(defn- run-admitted
  "Answer of an admitted call. Binds `annotate/*carto-call*` and the call's
   receipt, then runs the work directly when `timeout-ms` is nil (exceptions
   propagate) or through `run-bounded` otherwise."
  [ctx handler params timeout-ms]
  (let [work (call-work ctx handler params timeout-ms)]
    (binding [annotate/*carto-call* {:command (:canonical ctx) :params params}
              edit-progress/*receipt* (:receipt ctx)]
      (if (nil? timeout-ms)
        (work)
        (run-bounded ctx work timeout-ms)))))

(defn- invoke-with-timeout
  "Run carto `handler` on `params` under admission control, bounded by
   `timeout-ms` (nil = unbounded).

   A call its lane rejects runs nothing and answers the loud, retryable
   refusal naming the lane's occupants. An admitted call holds its permit
   until the handler returns, even past its caller's timeout; a timed-out
   call stays listed as an occupant, stamped timed out, and its cancel token
   is set. Bounded: a timeout or a handler exception answers a loud
   error-result. Unbounded: the handler is called directly and its
   exceptions propagate.

   A nested dispatch takes no second permit, owns its cancel token and sees
   its parents' tokens. The handler sees `annotate/*carto-call*`,
   `stripe-lock/*holder-context*` and, for a receipt command, a call-local
   write receipt and its budget (`edit-progress/*call-timeout-ms*`); a
   timeout or exception after a journaled write answers from that receipt."
  [canonical handler params timeout-ms]
  (let [admitted (admit-call canonical params)]
    (if (r/ok? admitted)
      (run-admitted (call-context canonical (:ok admitted)) handler params timeout-ms)
      (:answer admitted))))

;; =============================================================================
;; Capability Describe
;; =============================================================================

(def ^:private capability-manifest
  "carto's CapabilityManifest, built once per JVM from the live dispatch keys.
   \"describe\" is unioned in beside \"help\": both dispatch from a cond branch
   rather than from a `handlers` entry, so both are dispatchable while absent
   from (keys handlers)."
  (delay (capability/manifest (conj (keys handlers) "describe"))))

(defn- describe-catalog
  "T1 payload for a describe call carrying no :of.

   -> {:tool :description :commands :coverage :next}. :commands is the declared
   command catalog (summary, required/optional param names, declaration status,
   stability, effects, group); :coverage carries declared / schematized / total
   plus the sorted names of every dispatchable command with no declaration."
  [manifest]
  {:tool        (:tool manifest)
   :description (:description manifest)
   :commands    (spi-cap/catalog manifest)
   :coverage    (spi-cap/coverage manifest)
   :next        (str "command=describe with :of <command-name> returns that command's "
                     "full contract: params with types and descriptions, plus runnable "
                     "examples. command=help documents every dispatchable command, "
                     "declared or not.")})

(defn- describe-declared
  "T2 payload for a declared command: `contract` with its :schema rendered as
   the fully-qualified name of the registry key, so the emitted value stays
   usable as one."
  [contract]
  (cond-> contract
    (:schema contract) (update :schema #(subs (str %) 1))))

(defn- describe-undeclared
  "T2 payload for a dispatchable command that carries no CommandSpec: its
   :capability/undeclared contract plus a :note naming the surface that does
   document it. When the command has a derived op-schema its :params are
   attached, so a client advertising a thin tool schema can still fetch one
   command's parameters on demand."
  [contract]
  (let [params (op-schemas/command-input-properties (:command contract))]
    (cond-> (assoc contract :note
                   (str (:command contract) " is dispatchable but carries no capability "
                        "declaration, so no examples or effects exist for it yet. "
                        (if params
                          ":params lists its parameters, derived from its op-schema. "
                          "No machine-readable params exist for it either. ")
                        "Use command=help for its prose usage."))
      params (assoc :params params))))

(defn- describe-unknown
  "Error payload for an :of that names no carto command. Enumerates the declared
   commands and counts the dispatchable ones still undeclared.

   -> {:error :tool :declared :undeclared-count :total :next}."
  [manifest of]
  (let [{:keys [total declared schematized undeclared]} (spi-cap/coverage manifest)]
    {:error            (str "describe: no carto command named " (pr-str of) ". "
                            declared " of " total " carto commands carry a capability "
                            "declaration (" schematized " of them with a resolvable "
                            "schema); the other " (count undeclared) " are dispatchable "
                            "but undeclared, and are documented only by command=help.")
     :tool             (:tool manifest)
     :declared         (vec (keys (spi-cap/catalog manifest)))
     :undeclared-count (count undeclared)
     :total            total
     :next             "command=describe with no :of returns the whole catalog."}))

(defn- describe-result
  "MCP text result for command=describe. Every branch renders INSIDE the single
   :text payload — a sibling key on the result map never reaches the caller.

   :of names one command and is resolved separator-insensitively, exactly as the
   dispatcher resolves :command; a non-string :of is stringified. Four shapes:
   the catalog (no :of), the full contract (declared command), a
   :capability/undeclared contract carrying a :note (dispatchable, undeclared),
   and an :error enumerating the declared commands (no such command)."
  [params]
  (let [manifest @capability-manifest
        of       (when-let [v (:of params)]
                   (not-empty (str/trim (if (keyword? v) (name v) (str v)))))]
    (text-result
     (if-not of
       (describe-catalog manifest)
       (let [command  (or (cmd-resolve/resolve-key handler-index of) of)
             contract (spi-cap/command-contract manifest command)]
         (cond
           (nil? contract)                             (describe-unknown manifest of)
           (= :capability/declared (:status contract)) (describe-declared contract)
           :else                                       (describe-undeclared contract)))))))

(defn- prepared-params
  "`coerced` with `canonical`'s param aliases folded. A write command also
   gets every preview spelling folded onto :preview? and, without an
   explicit scope, the scope of its absolute :file's project root."
  [canonical coerced]
  (cond->> (param-alias/fold-command-aliases canonical coerced)
    (write-commands canonical)
    dry-run-as-preview
    (and (write-commands canonical)
         (not (explicit-scope? coerced)))
    write-scope/with-file-scope))

(defn- guard-params
  "Param-guard outcome for `canonical`: {:error conflict} when two name keys
   of `coerced` disagree, else `param-guard/guard-command` over `params0`
   without its transport keys."
  [canonical coerced params0]
  (if-let [conflict (param-alias/name-conflict canonical coerced)]
    {:error conflict}
    (param-guard/guard-command canonical (strip-transport-params params0))))

(defn- call-plan
  "The normalized call for `raw-params`: {:raw-cmd :cmd-token :canonical
   :guarded :params}. Params are normalized, wire-coerced, alias-folded and
   guarded; :params is the guard's accepted set plus the transport keys when
   the guard passed, else the prepared params."
  [raw-params]
  (let [coerced   (param-coerce/coerce-wire-params (normalize-params raw-params))
        raw-cmd   (when (:command coerced) (name (:command coerced)))
        canonical (when raw-cmd (cmd-resolve/resolve-key handler-index raw-cmd))
        params0   (prepared-params canonical coerced)
        guarded   (when canonical (guard-params canonical coerced params0))]
    {:raw-cmd   raw-cmd
     :cmd-token (some-> raw-cmd str/lower-case str/trim)
     :canonical canonical
     :guarded   guarded
     :params    (if (:ok guarded)
                  (merge (select-keys params0 transport-param-keys) (:ok guarded))
                  params0)}))

(defn- answered
  "Err ending the dispatch railway with `answer` as the call's reply."
  [answer]
  (r/err :carto/answered {:answer answer}))

(defn- answer-builtin
  "Answers `help` and `describe`, which no handler serves; ok `plan` for
   every other command."
  [{:keys [cmd-token params] :as plan}]
  (case cmd-token
    "help"     (answered (text-result help-payload))
    "describe" (answered (describe-result params))
    (r/ok plan)))

(defn- require-known-command
  "Ok `plan` when its command resolved to a handler, else the unknown-command
   answer listing the command tree."
  [{:keys [canonical raw-cmd] :as plan}]
  (if canonical
    (r/ok plan)
    (answered
     (error-result (str "Unknown command: " raw-cmd
                        ". Commands are separator-insensitive ('write form', "
                        "'write-form' and 'write_form' all work). Available: "
                        (cmd-resolve/render-command-tree (cmd-resolve/command-tree (keys handlers))))))))

(defn- require-guard-pass
  "Ok `plan` when its params passed the guard, else the guard's refusal with
   any :unknown-params and :invalid-values it named."
  [{:keys [canonical guarded] :as plan}]
  (if (:error guarded)
    (answered
     (error-result (str canonical ": " (:error guarded))
                   (cond-> {:command canonical}
                     (:unknown guarded) (assoc :unknown-params (:unknown guarded))
                     (:invalid guarded) (assoc :invalid-values (:invalid guarded)))))
    (r/ok plan)))

(defn- scope-refusal
  "Refusal text for an index or write `canonical` whose `params` carry no
   explicit scope, else nil."
  [canonical params]
  (when-not (explicit-scope? params)
    (cond
      (index-commands canonical)
      (str canonical ": refusing to index without an explicit scope. A bare '"
           canonical "' would silently target the MCP server's working "
           "directory, not your project. Pass :scope \"<project-id-or-abs-path>\", "
           ":scopes [...] for multi-project, or :directory \"<abs-path>\".")

      (write-commands canonical)
      (str canonical ": refusing to write without an explicit scope. A bare '"
           canonical "' resolves its paths against the MCP server's working "
           "directory, not your project. Pass :scope \"<project-id-or-abs-path>\" "
           "or :directory \"<abs-path>\"."))))

(defn- require-explicit-scope
  "Ok `plan` unless it is an index or write command with no explicit scope,
   which is refused."
  [{:keys [canonical params] :as plan}]
  (if-let [refusal (scope-refusal canonical params)]
    (answered (error-result refusal))
    (r/ok plan)))

(defn- scope-entries
  "Read a `:scopes` value into a flat vector of scope strings. A string is
   one scope; a sequential value is flattened. ::unreadable for any other
   value (a keyword, a number, a map, a nested non-string)."
  [v]
  (cond
    (nil? v) []
    (string? v) (if (str/blank? v) [] [v])
    (sequential? v) (reduce (fn [acc x]
                              (if (= ::unreadable acc)
                                (reduced acc)
                                (let [r (scope-entries x)]
                                  (if (= ::unreadable r) r (into acc r)))))
                            [] v)
    :else ::unreadable))

(defn- own-scopes
  "The scopes one params map names itself: :scope, :scopes and :directory.
   A :scopes given as a STRING is one scope, not its characters, and a
   nested list is flattened. Returns {:scopes [...]} or {:error refusal}
   when :scopes carries a value no scope can be read from."
  [{:keys [scope scopes directory]}]
  (let [entries (scope-entries scopes)
        own     (cond-> []
                  (and (string? scope) (not (str/blank? scope))) (conj scope))]
    (if (= ::unreadable entries)
      {:error (str "scope refused (data-safety): :scopes must be a string or a"
                   " sequence of scope strings; got " (pr-str scopes)
                   ". Nothing was written.")}
      {:scopes (vec (distinct (cond-> (into own entries)
                                (and (string? directory) (not (str/blank? directory)))
                                (conj directory))))})))

(defn- merge-scope-scan
  "Combine scope scans: the first refusal wins, else the scopes concatenated."
  [& results]
  (reduce (fn [acc r]
            (cond
              (:error acc) acc
              (:error r)   r
              :else        (update acc :scopes into (:scopes r))))
          {:scopes []}
          results))

(defn- decode-nested
  "Read a nested :ops / :branches value the way the handler does: text goes
   through the shared op decoder chain, anything else is left as it is."
  [v]
  (if (string? v)
    (:ok (op/decode-text v))
    v))

(defn- nested-scopes
  "The scopes the OP MAPS of `params` name themselves, at any depth: each
   entry of :ops and of a :branches entry's :ops (a branch map's own
   :scope/:scopes/:directory too), recursing into an op's own :ops and
   :branches. Text-encoded :ops or :branches is decoded first.
   Returns {:scopes [...]} or {:error refusal}."
  [{:keys [ops branches]}]
  (letfn [(walk-seq [xs]
            (if (sequential? xs)
              (apply merge-scope-scan (map walk-node xs))
              {:scopes []}))
          (walk-node [m]
            (if-not (map? m)
              {:scopes []}
              (merge-scope-scan (own-scopes m)
                                (walk-seq (decode-nested (:ops m)))
                                (walk-seq (decode-nested (:branches m))))))]
    (merge-scope-scan (walk-seq (decode-nested ops))
                      (walk-seq (decode-nested branches)))))

(defn- named-scopes
  "Every scope `params` names: its own (`own-scopes`) and those of the op maps
   it carries at any depth (`nested-scopes`). -> {:scopes [...]} | {:error}"
  [params]
  (merge-scope-scan (own-scopes params) (nested-scopes params)))

(defn- require-live-scope
  "Ok `plan` unless it is a command that can change files and a scope it names
   (at any depth) is a checkout that is gone, or carries an unreadable
   `:scopes`, which is refused."
  [{:keys [canonical params] :as plan}]
  (if (source-changing? canonical)
    (let [{:keys [scopes error]} (named-scopes params)
          refusal (or error
                      (some #(config/gone-scope-refusal % canonical) scopes))]
      (if refusal
        (answered (error-result refusal))
        (r/ok plan)))
    (r/ok plan)))

(defn- gone-scope-note-of
  "The note a READ under `params` carries when a scope it names is a checkout
   that is gone (`config/gone-scope-note`), else nil. Never for a write
   command, which is refused instead (`require-live-scope`)."
  [{:keys [canonical params]}]
  (when-not (source-changing? canonical)
    (some #(config/gone-scope-note %) (:scopes (named-scopes params)))))

(defn- note-gone-scope
  "`answer` with the gone-scope note attached to its JSON payload when the
   command READ under a scope that named a gone checkout, else `answer`
   unchanged. A result carrying no JSON payload is left alone."
  [canonical params answer]
  (if-let [note (gone-scope-note-of {:canonical canonical :params params})]
    (merge-payload answer {:scope-note note})
    answer))

(defn- decode-qns
  "Ok `plan` with its qualified-name fields decoded, else the invalid-qn
   answer."
  [{:keys [canonical params] :as plan}]
  (let [decoded (coerce-command-qns canonical params)]
    (if (r/err? decoded)
      (answered (error-result (get-in decoded [:error :message])))
      (r/ok (assoc plan :params (:ok decoded))))))

(defn- handler-params
  "`params` as `canonical`'s handler receives them: scope-enriched unless the
   command is scope-optional, transport keys stripped. `multi` keeps the
   caller's cwd as :-caller-cwd, so each batched op resolves its scope from
   the caller exactly as a lone op does (`handle-multi`)."
  [canonical params]
  (let [stripped (strip-transport-params
                  (if (scope-optional-commands canonical)
                    params
                    (enrich-params-scope params)))
        cwd      (scope-source/caller-cwd params)]
    (cond-> stripped
      (and (= "multi" canonical) cwd) (assoc :-caller-cwd cwd))))

(defn- dispatch-failure
  "Answer of a dispatch that threw `e`: from the call's receipt for a receipt
   command, else '<canonical> failed: <message>'."
  [canonical e]
  (log/error "carto" canonical "failed:" (ex-message e))
  (let [failure (str canonical " failed: " (ex-message e))]
    (if (receipt-commands canonical)
      (edit-receipt-answer canonical edit-progress/*receipt* failure)
      (error-result failure))))

(defn- dispatch!
  "Run the planned call through its handler (`*handler-of*`), timed and
   bounded by `invoke-with-timeout`. Binds the caller identity (else the
   enclosing one) as `operation-events/*actor-id*` and, for a receipt
   command, a fresh receipt; a thrown exception answers `dispatch-failure`."
  [{:keys [canonical params]}]
  (let [actor-id    (or (caller-actor-id params) operation-events/*actor-id*)
        call-params (handler-params canonical params)
        handler     (*handler-of* canonical)
        timeout-ms  (resolve-timeout-ms call-params)]
    (binding [operation-events/*actor-id* actor-id
              edit-progress/*receipt* (when (receipt-commands canonical) (atom nil))]
      (try
        (timed-command canonical #(invoke-with-timeout canonical handler call-params timeout-ms))
        (catch Exception e
          (dispatch-failure canonical e))))))

(defn handle-codebase-map
  "Unified dispatch for carto commands: `raw-params` -> MCP text result.

   Command names are separator- and prefix-insensitive (`write-form`,
   `write_form`, `carto write form`; see command-resolve). Params are
   normalized, wire-coerced and alias-folded before any guard reads them
   (`call-plan`). `help` and `describe` answer without a handler. Then, in
   order: an unknown command, a param-guard refusal (closed param sets, name
   conflicts), an index or write command with no explicit scope, a write
   scoped to a checkout that is gone, and an invalid qualified name are each
   refused with nothing run. A write command
   with no scope but an absolute :file takes that file's project root.

   Otherwise the handler runs with :scope enriched from cwd (except the
   scope-optional datalog/q/multi), transport keys stripped, the caller
   identity bound as `operation-events/*actor-id*` (an enclosing binding
   survives a call without one), timed and bounded by `invoke-with-timeout`.
   A receipt command answers a post-journal failure from its write receipt.
   A READ that ran under a scope naming a checkout that is gone answers with
   `:scope-note` naming the checkout that answered (the parent's index), so
   the caller is not left believing it read the checkout it named."
  [raw-params]
  (let [result (-> (r/ok (call-plan raw-params))
                   (r/bind answer-builtin)
                   (r/bind require-known-command)
                   (r/bind require-guard-pass)
                   (r/bind require-explicit-scope)
                   (r/bind require-live-scope)
                   (r/bind decode-qns))]
    (if (r/ok? result)
      (let [{:keys [canonical params]} (:ok result)]
        (note-gone-scope canonical params (dispatch! (:ok result))))
      (:answer result))))

(defn handle-multi
  "N carto commands in one call.

   The composition root for the batch subsystem: it reifies
   `multi.ports/ICommandDispatcher` over THIS dispatcher and hands it down.
   Nothing below names `handle-codebase-map`, and a batched op is therefore
   gated exactly as a lone one - same scope guards, same qn coercion, same
   transport stripping, same per-call timeout.

   Each op runs under `multi.budget`: its :timeout-ms is clamped to what the
   batch's own bound has left (minus a 2 s margin), and an op with no time
   left is not dispatched and answers a failed row, so a batch whose later
   ops are slow returns the rows it finished instead of timing out whole.

   `canonical` admits `help` and `describe` by name: both resolve ahead of the
   handler table, so `handler-index` does not carry them."
  [params]
  (let [batch-ms   (resolve-timeout-ms params)
        caller-cwd (scope-source/caller-cwd params)
        t0         (System/currentTimeMillis)
        dispatch (budget/budgeted-dispatch
                  {:dispatch     handle-codebase-map
                   :now-ms       #(System/currentTimeMillis)
                   :deadline-ms  (when batch-ms (+ t0 (long batch-ms)))
                   :margin-ms    2000
                   :requested-ms resolve-timeout-ms
                   :exhausted    (fn [p]
                                   (error-result
                                    (str (:command p) " was not started: the multi batch's "
                                         batch-ms " ms budget has no time left for it. "
                                         "Earlier rows are complete; rerun this op on its own.")))})]
    (multi-ops/run
     (reify multi-ports/ICommandDispatcher
       (dispatch [_ op-params]
         (dispatch (cond-> op-params
                     (and caller-cwd (nil? (scope-source/caller-cwd op-params)))
                     (assoc :-caller-cwd caller-cwd))))
       (canonical [_ command]
         (let [token (some-> command str str/lower-case str/trim)]
           (if (#{"help" "describe"} token)
             token
             (cmd-resolve/resolve-key handler-index command))))
       (mutating? [_ command]
         (boolean (or (write-commands command) (index-commands command)))))
     params)))

;; =============================================================================
;; Tool Definition (IAddon contract)
;; =============================================================================

(defn wire-input-properties*
  "Deterministic union of the DERIVED MCP inputSchema :properties published on
   the wire — op-schemas first, detectors second — plus the merged conflict
   report. Excludes the hand-defined envelope keys, which are strings and can
   never collide with a derived (keyword) param.

   -> {:properties {param-kw json-prop}
       :conflicts  [{:param param-kw :winner k :losers [k ...]
                     :layer :op-schemas|:detectors|:cross}]}

   :cross names a detector param that overrides a canonical op-schema fragment.
   Detectors still merge last (unchanged wire), but the override is no longer
   silent: the capability suite ratchets :conflicts to zero."
  []
  (let [ops   (op-schemas/input-properties*)
        dets  (det/detector-input-properties*)
        cross (->> (:properties dets)
                   (keep (fn [[param prop]]
                           (when-let [op-prop (get (:properties ops) param)]
                             (when (not= op-prop prop)
                               {:param  param
                                :winner :detectors
                                :losers [:op-schemas]
                                :layer  :cross}))))
                   (sort-by :param)
                   vec)]
    {:properties (merge (:properties ops) (:properties dets))
     :conflicts  (into [] cat [(map #(assoc % :layer :op-schemas) (:conflicts ops))
                               (map #(assoc % :layer :detectors) (:conflicts dets))
                               cross])}))

(def tool-def
  {:name        "carto"
   :consolidated true
   :description (str "Structural codebase cartography: "
                     "auto (smart scan-or-sync entrypoint — recommended default), "
                     "scan (index codebase), status (scan progress), "
                     "cancel (clear scan-state — unstick orphaned :running scopes), "
                     "reset-scope (hard reset scan-state for a scope), "
                     "ns (namespace API surface), fn (function details+callers), "
                     "impact (what breaks), stale (what changed), sync (incremental update), "
                     "carto-editing-status (pipeline events+interceptors health), "
                     "read-form (form-level nav), "
                     "read-file (file/region enriched read — carto as the default read path: "
                     "per-form callers/callees/implements + file-level relations + "
                     "'how this file relates to the codebase' synthesis), "
                     "write-form (surgical form edit), "
                     "insert-form (add new top-level form), "
                     "delete-form (surgical top-level form removal, returns deleted source), "
                     "create-file (create a new file via :patch/create-file — refuses to clobber), "
                     "carto_definition/carto_callers/carto_callees/carto_implements/carto_search "
                     "(first-class KG queries — budgeted, gated, no file-read roundtrip), "
                     "datalog/q (read-only Datalog over the :carto code-graph slot — query the map AS DATA), "
                     "semantic-grep (embedding-ranked structural-grep via :carto vector backend), "
                     "carto_cut_edges (conformal-mapping cut analysis: partition :depends-on "
                     "edges of a qn-set into internal/outbound/inbound for ns extraction), "
                     "carto_verify_isomorphism (post-refactor call-graph integrity check: "
                     "rescan + diff pre/post edges, surfaces broken-edge/missing-require/"
                     "orphaned-reexport/new-edge faults), "
                     "carto_update_callers_requires (propagate ns extraction to every "
                     "caller's :require by composing cut-edges + ns-edit with atomic "
                     "snapshot/rollback), "
                     "rename-symbol (rename a symbol across all callers via KG edges), "
                     "extract-helper (create shared namespace + requires + caller rewrites + deletes as one rollback-safe transaction), "
                     "prune-requires (remove unused requires from a file), "
                     "recipe (run composable refactoring recipe: scan→classify→suggest), "
                     "recipe-list (list available recipes), "
                     "patterns-list (list the saved pattern library of named house rules), "
                     "ask (one question, modality auto-picked, with the choice reported), "
                     "understand (definition + edges + blast radius + observed runtime behaviour for one qn), "
                     "patterns-run (run one saved pattern over a scope), "
                     "formula (plan/certify blueprint formulas; preview by default), "
                     "candidate-preview (proof-carrying candidate search; preview-only), "
                     "rewrite (declarative match-rewrite DSL — pattern-substitute over AST, applies as CartoPatch), "
                     "carto_detect_list (enumerate registered carto detectors), "
                     "carto_detect (run a registered detector — ranked candidates with "
                     ":qn/:file/:line/:reason/:confidence). "
                     "carto_coverage (verify-ladder coverage gradient per rung for a scope). "
                     "Use command='help' for all.")
   :inputSchema {:type       "object"
                 ;; Param properties are SINGLE-SOURCED from the carto op-schemas
                 ;; (op-schemas/input-properties) — the same malli schemas that
                 ;; validate at the op boundary. The `command` discriminator is
                 ;; hand-defined here, but its :enum is `command-names` — derived
                 ;; from (keys handlers), so a new command cannot be rejected at
                 ;; the JSON-schema boundary it was never added to.
                 ;; See MALLI-P2-TOOLDOC.
                 ;; defcarto-op ops fold their advertised params in last via
                 ;; det/detector-input-properties (empty until one is registered).
                 :properties (merge
                              {"command" {:type        "string"
                                          :enum        command-names
                                          :description "Cartography operation to perform"}
                               "goal"       {:type ["object" "string"]
                                             :description "Candidate PreviewGoal map or safe EDN source. Required by candidate-preview."}
                               "config"     {:type ["object" "string"]
                                             :description "Candidate PreviewConfig map or safe EDN source. Optional for candidate-preview."}
                               ;; Cross-cutting caller-timeout budget applied to
                               ;; EVERY command via invoke-with-timeout — not a
                               ;; per-op arg, so hand-defined here beside command.
                               ;; Priority :timeout-ms (ms) > :timeout (seconds)
                               ;; > default; pass 0 to opt out (unbounded).
                               "timeout"    {:type        ["number" "string"]
                                             :description "Caller timeout budget in SECONDS (strings coerced). 0 = no timeout (unbounded). Overridden by :timeout-ms."}
                               "timeout-ms" {:type        ["number" "string"]
                                             :description "Caller timeout budget in MILLISECONDS (strings coerced). Takes priority over :timeout. 0 = no timeout (unbounded)."}}
                              (:properties (wire-input-properties*)))
                 :required   ["command"]}
   ;; The VAR, not the fn value: a captured value freezes this entry at load
   ;; time, so a reload of the handler cannot take effect through it. Needs
   ;; hive-addon >= 1.0.0, whose schema declares :handler as ifn?; 0.3.7 said
   ;; fn? and validate-addon refused a Var here.
   :handler     #'handle-codebase-map})

(def tool-defs
  "Cartography tool definitions for IAddon registration."
  [tool-def])
