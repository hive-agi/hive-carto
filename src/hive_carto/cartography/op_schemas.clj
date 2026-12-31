(ns hive-carto.cartography.op-schemas
  "Malli arg-schemas for carto ops, contributed by the carto addon into the
   shared hive-spi core-op registry (OCP: the addon owns its schemas as data;
   hive-spi / hive-mcp core stay carto-agnostic).

   `schemas` is the declarative bundle {schema-key malli-form}. `install!` /
   `uninstall!` are the lifecycle hooks the addon's IAddon initialize!/shutdown!
   call. `input-properties` unions the derived MCP inputSchema props across all
   registered carto schemas — the single-source tool-doc primitive.

   Schema permissiveness rule: gate schemas must be AS PERMISSIVE as the
   handler's existing tolerance (e.g. :scopes accepts blank/nil elements that
   are stripped downstream), never stricter — model what the op accepts today.
   Each per-op schema carries per-field :description so the derived MCP tool
   doc is single-sourced from the same malli forms that validate at the op
   boundary. The 53 per-op schemas were authored + verified against their
   handlers (paramKeys/selectKeys) in the MALLI-P2-TOOLDOC workflow
   (wf_1483e8b9); harvested from its journal after the polluted apply was
   reverted (postmortem 20260710131736-06ac2614)."
  (:require [hive-spi.schema.registry :as reg]
            [hive-spi.schema.derive :as der]
            [hive-spi.wire.edn :as wire]
            [clojure.string :as str]
            [clojure.tools.logging :as log]
            [hive-shape.fs.source-exts :as ext]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(defn- formula-plain-data?
  "True for recursively plain MCP/EDN data; rejects callables and host objects."
  [x]
  (cond
    (or (nil? x) (boolean? x) (number? x) (string? x)
        (keyword? x) (symbol? x))
    true

    (map? x)
    (and (every? #(or (keyword? %) (string? %)) (keys x))
         (every? formula-plain-data? (vals x)))

    (or (vector? x) (set? x))
    (every? formula-plain-data? x)

    :else false))

(defn- formula-plain-edn-map-param?
  "True for a safe EDN source/realized map containing only plain data."
  [x]
  (let [result (wire/read-edn-param x)
        value (:ok result)]
    (and (contains? result :ok)
         (map? value)
         (formula-plain-data? value))))

(defn- formula-facets-param?
  "True for safe EDN source/realized set of qualified facet keywords."
  [x]
  (let [result (wire/read-edn-param x)
        value (:ok result)]
    (and (contains? result :ok)
         (set? value)
         (every? qualified-keyword? value))))

(def lang-enum
  "The `:lang` provenance filter's value set, derived from the hive-shape
   dialect registry. Adding a dialect there widens this automatically."
  (into [:enum] (map name) ext/provenance-dialect-ids))

(def lang-param-doc
  (str "Dialect filter for carto_search — restrict to entries whose source file is "
       (str/join "/" (map #(str "." (name %)) ext/provenance-dialect-ids))
       ". Omit to match every dialect (back-compat: entries indexed before "
       "lang-provenance has no lang tag and won't match any dialect filter)."))

(def schemas
  "Declarative {schema-key malli-form} bundle for carto ops.
   Two baseline gates (search-args, qn-args) + 54 per-op arg-schemas grouped
   by op family. Every field is :optional unless the handler hard-requires it
   with no accepted alias; ints/bools modeled permissively ([:or :int :string])
   to tolerate MCP string-coercion; :closed false lets snake_case aliases pass."
  {;; ---- baseline: multi-field search + qn-addressed reads (P2-FAN) ----
   :carto/search-args
   [:map {:closed false}
    [:ns-pattern   {:optional true} [:maybe :string]]
    [:name-pattern {:optional true} [:maybe :string]]
    [:form-type    {:optional true} [:maybe :string]]
    [:visibility   {:optional true} [:maybe [:enum "public" "private"]]]
    [:lang         {:optional true} [:maybe lang-enum]]
    [:code-only?   {:optional true
                    :description "Drop entries that are data rather than code - deps.edn / bb.edn keys, vendored .clj-kondo configs. Applied BEFORE :limit, so the row budget is spent on code; on scope hive an unfiltered enumeration is 95% EDN. Entries predating lang-provenance are KEPT (exclusion, not whitelist)."}
                   [:maybe [:or :boolean :string]]]
    [:limit        {:optional true} [:maybe [:or :int :string]]]
    [:scope        {:optional true} [:maybe :string]]
    [:scopes       {:optional true} [:maybe [:vector [:maybe :string]]]]]

   ;; Shared by the qn-addressed read ops: definition/callers/callees/implements.
   ;; Maximally permissive — the handlers keep their own blank-qn guard.
   :carto/qn-args
   [:map {:closed false}
    [:qn       {:optional true} [:maybe :string]]
    [:function {:optional true} [:maybe :string]]
    [:scope    {:optional true} [:maybe :string]]]

   ;; carto_callers / carto_callees: qn-args plus the :paths row filter.
   :carto/edge-args
   [:map {:closed false}
    [:qn       {:optional true} [:maybe :string]]
    [:function {:optional true} [:maybe :string]]
    [:scope    {:optional true} [:maybe :string]]
    [:paths    {:optional true} [:maybe [:vector [:maybe :string]]]]]

   ;; ---- family: scan ----
   :carto/scan-args
   [:map {:closed false}
    [:scope {:optional true :description "Project scope: a project-id OR an absolute path. REQUIRED for scan/auto/sync (they refuse to silently scan the server cwd). Optional for queries (defaults to cwd-derived). Use 'scopes' for multi-project scan."} [:maybe :string]]
    [:scopes {:optional true :description "Multi-project scan: seq of project-ids / absolute paths — e.g. [\"hive-knowledge\" \"hive-agent\" \"hive-dsl\" \"hive-events\" \"hive-test\"]. Scopes run serially with per-scope error isolation; status is pollable per-scope."} [:maybe [:vector [:maybe :string]]]]
    [:force {:optional true :description "Rebuild even when nothing changed on disk. A scan normally SKIPS a scope whose files are all unchanged since the last scan (the delta gate); pass force=true to bypass it — the repair path for a corrupt, partial or suspect index."} [:maybe :boolean]]]

   :carto/sync-args
   [:map {:closed false}
    [:scope {:optional true :description "Project scope: a project-id OR an absolute path. REQUIRED for scan/auto/sync (they refuse to silently scan the server cwd). Optional for queries (defaults to cwd-derived). Use 'scopes' for multi-project scan."} [:maybe :string]]
    [:paths {:optional true :description "File/directory paths"} [:maybe [:vector [:maybe :string]]]]
    [:background {:optional true :description "Dispatch the sync in the background and answer at once with :status \"started\"; poll command='status' for the outcome, the same way scan is polled. Use it whenever more than a few files are stale: each stale file costs a kondo pass plus a whole-file embed, so a synchronous sync of even a small stale set can exceed the 120 s call bound. Named `background`, not `async`: the host dispatcher consumes a top-level `async` as its own queue flag before carto sees it."} [:maybe :boolean]]]

   :carto/auto-args
   [:map {:closed false}
    [:scope {:optional true :description "Project scope: a project-id OR an absolute path. REQUIRED for scan/auto/sync (they refuse to silently scan the server cwd). Optional for queries (defaults to cwd-derived). Use 'scopes' for multi-project scan."} [:maybe :string]]
    [:paths {:optional true :description "File/directory paths"} [:maybe [:vector [:maybe :string]]]]
    [:polyglot {:optional true :description "Polyglot tier routing for `auto`: \"auto\" (default) indexes non-Clojure sources when that tier is cold or stale, \"force\" always indexes it, \"off\" leaves it alone. The tier is skipped silently when the scope holds no non-Clojure source or no engine is installed — auto never fails the Clojure leg over the polyglot one."} [:maybe [:enum "auto" "force" "off"]]]]

   :carto/scan-polyglot-args
   [:map {:closed false}
    [:scope {:optional true :description "Project scope: a project-id OR an absolute path. REQUIRED for scan/auto/sync (they refuse to silently scan the server cwd). Optional for queries (defaults to cwd-derived). Use 'scopes' for multi-project scan."} [:maybe :string]]
    [:directory {:optional true :description "Absolute path to the project dir for scan/auto/sync. Alternative to :scope when you have a path, not a project-id — resolved to a project-id via .hive-project.edn (walk-up). Satisfies the explicit-scope requirement for index commands."} [:maybe :string]]
    [:mode {:optional true :description "Engine index depth: \"fast\" (default), \"moderate\" or \"full\". Deeper modes resolve more relations per file and cost proportionally more."} [:maybe [:enum "fast" "moderate" "full"]]]
    [:binary {:optional true :description "Absolute path to the polyglot analyzer executable, overriding the one found on PATH."} [:maybe :string]]
    [:paths {:optional true :description "REFUSED on this tier, and declared so the command REJECTS it loudly instead of accepting and discarding it. The polyglot analyzer's unit of work is a whole project directory, so a path list cannot narrow the scan. `carto scan :paths [...]` honours it for the Clojure tier."} [:maybe [:vector [:maybe :string]]]]]

   :carto/status-args
   [:map {:closed false}
    [:scope {:optional true :description "Project scope: a project-id OR an absolute path. REQUIRED for scan/auto/sync (they refuse to silently scan the server cwd). Optional for queries (defaults to cwd-derived). Use 'scopes' for multi-project scan."} [:maybe :string]]]

   :carto/schema-args
   [:map {:closed false}
    [:scope {:optional true :description "Project scope: a project-id OR an absolute path. REQUIRED for scan/auto/sync (they refuse to silently scan the server cwd). Optional for queries (defaults to cwd-derived). Use 'scopes' for multi-project scan."} [:maybe :string]]
    [:qn {:optional true :description "EXACT subject of the contract — the fully-qualified fn it constrains. Exact rather than a prefix: a contract attaches to one fn, and a prefix would answer about a different fn sharing a name prefix."} [:maybe :string]]
    [:ns-pattern {:optional true :description "Namespace PREFIX over the contract's subject, matching how the other carto reads treat this param."} [:maybe :string]]
    [:head {:optional true :description "Contract dialect: \"=>\" for malli, \"fdef\" for clojure.spec. Omit for both."} [:maybe [:enum "=>" "fdef"]]]
    [:limit {:optional true :description "Max results (default 50; datalog/q default 1000)"} [:maybe [:or :int :string]]]]

   :carto/types-args
   [:map {:closed false}
    [:scope {:optional true :description "Project scope: a project-id OR an absolute path. Optional here (defaults to the cwd-derived scope); `types` is a READ and indexes nothing."} [:maybe :string]]
    [:ns-pattern {:optional true :description "Namespace PREFIX, matching every other carto read. Tried against the type's own namespace AND the namespace of the subject it constrains, so a contract filed elsewhere still answers for the fn it is about."} [:maybe :string]]
    [:qn {:optional true :description "EXACT qualified name. Matches a type's OWN qn or the :subject it constrains — asking for a fn by name finds the contract on it, which is filed under the schema, not under the fn."} [:maybe :string]]
    [:dialect {:optional true :description "Restrict to one registered dialect: malli | clojure-spec | typed-clojure | ansatz | hive-schemas | clojure-host | polyglot, or any id an addon registered. The live chain is echoed as :dialects on every answer; a leading colon is optional."} [:maybe :string]]
    [:kind {:optional true :description "Restrict to one kind of construct: contract | schema | alias | annotation | protocol | record | interface | class | enum | type | dispatch | kernel | proof | property-suite | proof-suite | type-check-suite. Open set — a dialect brings its own kinds."} [:maybe :string]]
    [:tier {:optional true :description "Restrict to evidence at one ladder rung: structural | malli | typed | generative | proof. Same vocabulary the CARTO-VERIFY certificate ladder uses."} [:maybe :string]]
    [:source {:optional true :description "Which legs run. \"both\" (default) | \"index\" (indexed forms only — FAST but blind to t/ann, t/defalias and malli schema bodies, which the scanner mints no entry for) | \"source\" (read the files instead). An index-only answer reports a fully annotated namespace as untyped, so prefer the default unless you are measuring the index itself."} [:maybe [:enum "both" "index" "source"]]]
    [:limit {:optional true :description "Cap on the LISTING (default 100). :count stays the full match count, so a truncated list beside a full count is how you know to narrow."} [:maybe [:or :int :string]]]
    [:max-files {:optional true :description "Cap on how many files the source leg reads (default 400). When it bites, the answer carries :source/capped? and :source/files-available."} [:maybe [:or :int :string]]]
    [:max_files {:optional true :description "JSON-safe alias for max-files."} [:maybe [:or :int :string]]]]

   :carto/stale-args
   [:map {:closed false}
    [:scope {:optional true :description "Project scope: a project-id OR an absolute path. REQUIRED for scan/auto/sync (they refuse to silently scan the server cwd). Optional for queries (defaults to cwd-derived). Use 'scopes' for multi-project scan."} [:maybe :string]]]

   :carto/cancel-args
   [:map {:closed false}
    [:scope {:optional true :description "Project scope: a project-id OR an absolute path. REQUIRED for scan/auto/sync (they refuse to silently scan the server cwd). Optional for queries (defaults to cwd-derived). Use 'scopes' for multi-project scan."} [:maybe :string]]]

   :carto/reset-scope-args
   [:map {:closed false}
    [:scope {:optional true :description "Project scope: a project-id OR an absolute path. REQUIRED for scan/auto/sync (they refuse to silently scan the server cwd). Optional for queries (defaults to cwd-derived). Use 'scopes' for multi-project scan."} [:maybe :string]]]

   :carto/carto-editing-status-args
   [:map {:closed false}]

   ;; ---- family: nav ----
   :carto/fn-args
   [:map {:closed false}
    [:qn {:optional true :description "Qualified name ns/fn-name — canonical identifier across carto commands (read-form, write-form, delete-form, rename-symbol, carto_definition, carto_callers, carto_callees, carto_implements, fn, impact)"} [:maybe :string]]
    [:function {:optional true :description "DEPRECATED alias for qn. Accepted everywhere qn is, but prefer qn in new code"} [:maybe :string]]
    [:scope {:optional true :description "Project scope: a project-id OR an absolute path. REQUIRED for scan/auto/sync (they refuse to silently scan the server cwd). Optional for queries (defaults to cwd-derived). Use 'scopes' for multi-project scan."} [:maybe :string]]]

   :carto/impact-args
   [:map {:closed false}
    [:qn {:optional true :description "Qualified name ns/fn-name — canonical identifier across carto commands (read-form, write-form, delete-form, rename-symbol, carto_definition, carto_callers, carto_callees, carto_implements, fn, impact)"} [:maybe :string]]
    [:function {:optional true :description "DEPRECATED alias for qn. Accepted everywhere qn is, but prefer qn in new code"} [:maybe :string]]
    [:namespace {:optional true :description "Namespace name (for ns/fn/impact; run-tests: single test ns to run)"} [:maybe :string]]
    [:scope {:optional true :description "Project scope: a project-id OR an absolute path. REQUIRED for scan/auto/sync (they refuse to silently scan the server cwd). Optional for queries (defaults to cwd-derived). Use 'scopes' for multi-project scan."} [:maybe :string]]
    [:depth {:optional true :description "Impact traversal depth (default: 2)"} [:maybe [:or :int :string]]]
    [:paths {:optional true :description "File/directory paths"} [:maybe [:vector [:maybe :string]]]]]

   :carto/impact-tests-args
   [:map {:closed false}
    ;; Shared params keep the shape (and the doc) the other commands publish;
    ;; the impact-tests reading of each is in the tools.clj help prose.
    [:files {:optional true} [:maybe [:or [:vector :string] :string]]]
    [:paths {:optional true} [:maybe [:vector [:maybe :string]]]]
    [:base {:optional true} [:maybe :string]]
    [:head {:optional true} [:maybe :string]]
    [:scope {:optional true} [:maybe :string]]
    [:directory {:optional true} [:maybe :string]]
    [:depth {:optional true} [:maybe [:or :int :string]]]]

   :carto/read-form-args
   [:map {:closed false}
  [:qn {:optional true :description "Qualified name ns/fn-name or @path~fingerprint structural address"} [:maybe :string]]
  [:function {:optional true :description "DEPRECATED alias for qn. Accepted everywhere qn is, but prefer qn in new code"} [:maybe :string]]
  [:address {:optional true :description "Hive Shape FormAddress string. Structural @path~fingerprint addresses require file."} [:maybe :string]]
  [:scope {:optional true :description "Project scope: a project-id OR an absolute path."} [:maybe :string]]
  [:mode {:optional true :description "Enrichment mode for read-form / read-file" :enum ["auto" "full" "minimal"]} [:maybe [:enum "auto" "full" "minimal"]]]
  [:file {:optional true :description "Absolute file path; required for structural FormAddress resolution"} [:maybe :string]]]

   ;; read-file: file/region-level enriched read. file is required (handler
   ;; blank-guards → graceful error), so kept :optional here — never stricter
   ;; than the handler's boundary tolerance. start/end-line coerce-int (str ok).
   :carto/read-file-args
   [:map {:closed false}
    [:file {:optional true :description "Absolute path to a Clojure source file (required)"} [:maybe :string]]
    [:scope {:optional true :description "Project scope: a project-id OR an absolute path. REQUIRED for scan/auto/sync (they refuse to silently scan the server cwd). Optional for queries (defaults to cwd-derived). Use 'scopes' for multi-project scan."} [:maybe :string]]
    [:mode {:optional true :description "read-file mode: auto|full|minimal (enriched) or raw (literal file text — exact bytes incl. standalone comments/whitespace, no KG enrichment; honours start-line/end-line)" :enum ["auto" "full" "minimal" "raw"]} [:maybe [:enum "auto" "full" "minimal" "raw"]]]
    [:start-line {:optional true :description "1-based start line — restrict read-file enrichment to a line region (strings coerced)"} [:maybe [:or :int :string]]]
    [:end-line {:optional true :description "1-based end line — restrict read-file enrichment to a line region (strings coerced)"} [:maybe [:or :int :string]]]
    [:max-lines {:optional true :description "[read-file] Line budget of a whole-file raw read (default 400; 0 reads the whole file). A longer file answers its first page with truncated? true and next {start-line end-line}, the range to ask for next. An explicit start-line/end-line range is answered in full."} [:maybe [:or :int :string]]]]

   :carto/ns-args
   [:map {:closed false}
    [:namespace {:optional true :description "Namespace name (for ns/fn/impact; run-tests: single test ns to run)"} [:maybe :string]]
    [:scope {:optional true :description "Project scope: a project-id OR an absolute path. REQUIRED for scan/auto/sync (they refuse to silently scan the server cwd). Optional for queries (defaults to cwd-derived). Use 'scopes' for multi-project scan."} [:maybe :string]]]

   :carto/carto-refs-args
   [:map {:closed false}
    [:qn {:optional true :description "Qualified name ns/fn-name — canonical identifier across carto commands (read-form, write-form, delete-form, rename-symbol, carto_definition, carto_callers, carto_callees, carto_implements, fn, impact)"} [:maybe :string]]
    [:symbol {:optional true :description "Symbol for ns-edit refer ops; [action_plan split-rebound-symbol] rebound binding name"} [:maybe :string]]
    [:source {:optional true :description "[carto_refs] Reference source: \"kg\" (stored :depends-on edges, the default for a symbol target; works offline but only as fresh as the last scan), \"live\" (clj-kondo over source, whole-scope work capped at 2 concurrent runs JVM-wide; the default for a keyword target), or \"both\" (live for display + a live-vs-stored cross-check whose :only-live flags caller defs missing from the KG's edges)." :enum ["live" "kg" "both"]} [:maybe [:enum "live" "kg" "both"]]]
    [:scope {:optional true :description "Project scope: a project-id OR an absolute path. REQUIRED for scan/auto/sync (they refuse to silently scan the server cwd). Optional for queries (defaults to cwd-derived). Use 'scopes' for multi-project scan."} [:maybe :string]]
    [:scopes {:optional true :description "Multi-project scan: seq of project-ids / absolute paths"} [:maybe [:vector [:maybe :string]]]]
    [:paths {:optional true :description "File/directory paths"} [:maybe [:vector [:maybe :string]]]]
    [:file {:optional true :description "Absolute file path for single-file mode"} [:maybe :string]]
    [:directory {:optional true :description "Absolute path to the project dir for scan/auto/sync. Alternative to :scope when you have a path, not a project-id — resolved to a project-id via .hive-project.edn (walk-up). Satisfies the explicit-scope requirement for index commands."} [:maybe :string]]
    [:limit {:optional true :description "Max results (default 50; datalog/q default 1000)"} [:maybe [:or :int :string]]]
    [:context {:optional true :description "[carto_refs] Attach the source line to each reference hit (default true). Pass false to skip the file reads."} [:maybe :boolean]]]

   ;; ---- family: search ----
   :carto/multi-search-args
   [:map {:closed false} [:scope {:optional true, :description "Project scope: a project-id OR an absolute path. REQUIRED for scan/auto/sync (they refuse to silently scan the server cwd). Optional for queries (defaults to cwd-derived). Use 'scopes' for multi-project scan."} [:maybe :string]] [:scopes {:optional true, :description "Multi-project scan: seq of project-ids / absolute paths — e.g. [\"hive-knowledge\" \"hive-agent\" \"hive-dsl\" \"hive-events\" \"hive-test\"]. Scopes run serially with per-scope error isolation; status is pollable per-scope."} [:maybe [:vector [:maybe :string]]]] [:query {:optional true, :description "Natural-language query for semantic-grep / carto_multi_search (embedding-ranked). Also accepted as the Datalog source for datalog/q."} [:maybe :string]] [:queries {:optional true, :description "[carto_multi_search] Several natural-language queries in one call, e.g. [\"retry backoff\" \"rate limit\"]: each runs as :query, the hits are merged and re-ranked, and :per-query reports each query's hit count."} [:maybe [:vector [:maybe :string]]]] [:pattern {:optional true, :description "Clojure source text of a structural pattern"} [:maybe :string]] [:ns-pattern {:optional true, :description "Namespace pattern. carto_search / carto_multi_search read it as a PREFIX (a namespace must START with it: \"hive-mcp.memory\" hits, plain \"memory\" does not); add * for a glob, so \"*memory*\" is the contains form. semantic-grep instead treats it as a plain SUBSTRING filter."} [:maybe :string]] [:name-pattern {:optional true, :description "Name filter. carto_search / carto_multi_search read it as EXACT whole-name equality (\"rerank\" matches only a form NAMED rerank); use \"/re/\" for a regex re-find (the substring escape hatch) or * for a glob. structural-grep has its own match-mode param instead."} [:maybe :string]] [:form-type {:optional true, :description "Form type filter for structural-grep / semantic-grep / carto_search"} [:maybe :string]] [:visibility {:optional true, :description "Visibility filter (public|private)"} [:maybe [:enum "public" "private"]]] [:lang {:optional true, :description lang-param-doc} [:maybe lang-enum]] [:limit {:optional true, :description "Max results (default 50; datalog/q default 1000)"} [:maybe [:or :int :string]]] [:modes {:optional true, :description "[carto_multi_search] Explicit query-model override — any of \"tag\" / \"semantic\" / \"structural\". Omit to auto-derive from the params present."} [:maybe [:vector [:maybe :string]]]] [:kg-rank? {:optional true, :description "[carto_multi_search] Enrich top hits with KG caller-count centrality before ranking."} [:maybe :boolean]]]

   :carto/semantic-grep-args
   [:map {:closed false} [:query {:description "Natural-language query for semantic-grep / carto_multi_search (embedding-ranked). Also accepted as the Datalog source for datalog/q."} :string] [:scope {:optional true, :description "Project scope: a project-id OR an absolute path. REQUIRED for scan/auto/sync (they refuse to silently scan the server cwd). Optional for queries (defaults to cwd-derived). Use 'scopes' for multi-project scan."} [:maybe :string]] [:limit {:optional true, :description "Max results (default 50; datalog/q default 1000)"} [:maybe [:or :int :string]]] [:ns-pattern {:optional true, :description "Namespace pattern. carto_search / carto_multi_search read it as a PREFIX (a namespace must START with it: \"hive-mcp.memory\" hits, plain \"memory\" does not); add * for a glob, so \"*memory*\" is the contains form. semantic-grep instead treats it as a plain SUBSTRING filter."} [:maybe :string]] [:form-type {:optional true, :description "Form type filter for structural-grep / semantic-grep / carto_search"} [:maybe :string]] [:visibility {:optional true, :description "Visibility filter (public|private)"} [:maybe [:enum "public" "private"]]]]

   :carto/structural-search-args
   [:map {:closed false} [:pattern {:description "Clojure source text of a structural pattern"} :string] [:paths {:optional true, :description "File/directory paths"} [:maybe [:vector [:maybe :string]]]] [:file {:optional true, :description "Absolute file path for single-file mode"} [:maybe :string]]]

   :carto/structural-grep-args
   [:map {:closed false} [:form-type {:optional true, :description "Form type filter for structural-grep / semantic-grep / carto_search"} [:maybe :string]] [:name-pattern {:optional true, :description "Name filter for structural-grep. LITERAL (exact equality) by default — pass match-mode 'glob' (*, ?) or 'regex' for wildcards; a bare '*foo*' with no match-mode matches nothing."} [:maybe :string]] [:match-mode {:optional true, :description "[structural-grep] Name-pattern interpretation: literal (default), glob, or regex."} [:maybe [:enum "literal" "glob" "regex"]]] [:arity {:optional true, :description "Arity filter for structural-grep"} :any] [:ns-pattern {:optional true, :description "Namespace pattern. structural-grep reads it as an EXACT literal namespace unless match-mode is glob or regex — and a bare literal ns is resolved through the carto index to ONLY that ns's file(s), so the walk never touches the whole tree. Unlike carto_search this is NOT a prefix: \"hive-mcp.memory\" matches that one namespace, not its children — use match-mode glob with \"hive-mcp.memory.*\" for the subtree."} [:maybe :string]] [:scope {:optional true, :description "Project scope: a project-id OR an absolute path. REQUIRED for scan/auto/sync (they refuse to silently scan the server cwd). Optional for queries (defaults to cwd-derived). Use 'scopes' for multi-project scan."} [:maybe :string]] [:directory {:optional true, :description "Absolute path to the project dir for scan/auto/sync. Alternative to :scope when you have a path, not a project-id — resolved to a project-id via .hive-project.edn (walk-up). Satisfies the explicit-scope requirement for index commands."} [:maybe :string]] [:file {:optional true, :description "Absolute file path for single-file mode"} [:maybe :string]] [:paths {:optional true, :description "File/directory paths"} [:maybe [:vector [:maybe :string]]]] [:limit {:optional true, :description "Max hits returned (default 50). Results past the cap are dropped and :truncated? is set with the true :total — an uncapped grep over a whole scope otherwise blows the tool-result token budget. structural-grep filters by form-type/name/arity/ns only; for an s-expression AST pattern use structural-search :pattern or `carto ask`."} [:maybe [:or :int :string]]]]

   ;; ---- family: editing ----
   :carto/write-form-args
   [:map {:closed false}
  [:qn {:optional true :description "Qualified name ns/fn-name or @path~fingerprint structural address"} [:maybe :string]]
  [:function {:optional true :description "DEPRECATED alias for qn"} [:maybe :string]]
  [:address {:optional true :description "Hive Shape FormAddress string. Structural @path~fingerprint addresses require file."} [:maybe :string]]
  [:new-body {:description "Replacement source for the addressed syntax"} [:maybe :string]]
  [:scope {:optional true :description "Project scope"} [:maybe :string]]
  [:file {:optional true :description "Absolute file path; required for structural FormAddress resolution"} [:maybe :string]]
  [:preview? {:optional true :description "Dry-run mode"} [:maybe :boolean]]
  [:preview-variant {:optional true :description "Preview render variant (:minimal|:verbose|:form-only|:unified-diff)"} [:maybe [:or :string :keyword]]]
  [:position {:optional true :description "\"replace\" (default) replaces the qn form. \"after\"/\"before\" INSERT new-body next to the qn form (anchor kept, routed to insert-form). Any other value is refused."} [:maybe [:or :string :keyword]]]
  [:target-line {:optional true :description "1-based line. Without qn: with file, addresses the WHOLE top-level form starting on that line, so a nameless form such as (m/=> f schema) or (comment ...) is rewritten by file + target-line + new-body. With target-col: the inner sexp at line+col is patched instead."} [:maybe [:or :int :string]]]
  [:target-col {:optional true :description "1-based col of inner sexp to patch (requires target-line)"} [:maybe [:or :int :string]]]
  [:verify-load? {:optional true :description "After a successful write, reload the written file in the live JVM to confirm it compiles; attaches :load-verify {:load-ok? :load-results [{:file :status :error :cause}]}. A reload that reports success without redefining the written form is :status :line-drift and fails :load-ok?. Default off."} [:maybe :boolean]]
  [:rollback-on-load-fail? {:optional true :description "When verify-load? is on and the reload fails (compile error or confirmed :line-drift), restore the file's pre-image and return :load-verify-failed. Default off."} [:maybe :boolean]]
  [:repair-aliases? {:optional true :description "With verify-load?: when the reload is refused because an alias of the reloaded namespace still points at another namespace, ns-unalias that one stale alias and retry the load once. No namespace is removed; a failed retry puts the alias back; :alias-repair in the load result reports it. Default off: the failure carries :alias-conflict with the exact repair form."} [:maybe :boolean]]
  [:allow-ns-spec-loss? {:optional true :description "Declare that a whole-form ns rewrite intentionally drops a :require / :import / :refer / alias the current ns form declares. Without it such a write is REFUSED on every write-form path (indexed, ns→file fallback, single-file, positional, structural address) — retyping an ns form loses specs silently. Prefer ns-edit, which changes specs without retyping the form."} [:maybe :boolean]]]

   :carto/insert-form-args
   [:map {:closed false}
    [:file     {:description "Absolute file path for single-file mode"} [:maybe :string]]
    [:new-body {:description "Replacement form source (write-form) or new form (insert-form)"} [:maybe :string]]
    [:after    {:optional true :description "Form to insert after (insert-form): a qualified anchor NAME, not form text; missing/ambiguous anchors are refused"} [:maybe :string]]
    [:before   {:optional true :description "Form to insert before (insert-form): a qualified anchor NAME, not form text; contradictory after/position refused"} [:maybe :string]]
    [:qn {:optional true :description "Anchor qn, combined with :position before|after"} [:maybe :string]]
    [:anchor {:optional true :description "Alias for :qn insertion anchor"} [:maybe :string]]
    [:function {:optional true :description "Legacy alias for :qn insertion anchor"} [:maybe :string]]
    [:position {:optional true :description "before|after direction, requires a resolved anchor; never silently appends at EOF"} [:maybe [:or :string :keyword]]]
    [:target-line {:optional true :description "Not an insert-form coordinate: refused without an anchor (never implies EOF append) and refused with one (the anchor alone places the form)"} [:maybe [:or :int :string]]]
    [:scope    {:optional true :description "Project scope: a project-id OR an absolute path. REQUIRED for scan/auto/sync (they refuse to silently scan the server cwd). Optional for queries (defaults to cwd-derived). Use 'scopes' for multi-project scan."} [:maybe :string]]
    [:preview? {:optional true :description "Dry-run mode"} [:maybe :boolean]]]

   :carto/delete-form-args
   [:map {:closed false}
  [:qn {:optional true :description "Qualified name ns/fn-name or @path~fingerprint structural address"} [:maybe :string]]
  [:function {:optional true :description "DEPRECATED alias for qn"} [:maybe :string]]
  [:address {:optional true :description "Hive Shape FormAddress string. Structural @path~fingerprint addresses require file."} [:maybe :string]]
  [:scope {:optional true :description "Project scope"} [:maybe :string]]
  [:file {:optional true :description "Absolute file path; required for structural FormAddress resolution"} [:maybe :string]]
  [:preview? {:optional true :description "Dry-run mode"} [:maybe :boolean]]
  [:target-line {:optional true :description "1-based top-level form coordinate for legacy qn disambiguation"} [:maybe :int]]]

   :carto/create-file-args
   [:map {:closed false}
    [:path     {:optional true :description "Absolute path to new file (create-file)"} [:maybe :string]]
    [:file     {:optional true :description "Alias for :path when creating a file (create-file)"} [:maybe :string]]
    [:content  {:description "Full file body as a string (create-file)"} [:maybe :string]]
    [:scope    {:optional true :description "Project scope: a project-id OR an absolute path. REQUIRED for scan/auto/sync (they refuse to silently scan the server cwd). Optional for queries (defaults to cwd-derived). Use 'scopes' for multi-project scan."} [:maybe :string]]
    [:preview? {:optional true :description "Dry-run mode"} [:maybe :boolean]]]

   :carto/ensure-require-args
   [:map {:closed false}
    [:file  {:description "Absolute file path for single-file mode"} [:maybe :string]]
    [:ns    {:description "Namespace to require (ensure-require) or to analyze for extraction candidates (suggest-extraction)"} [:maybe :string]]
    [:as    {:optional true :description "Alias for :as (ensure-require)"} [:maybe :string]]
    [:refer {:optional true :description "Symbol names for :refer"} [:maybe [:vector [:maybe :string]]]]]

   :carto/ns-edit-args
   [:map {:closed false}
    [:file     {:description "Absolute file path for single-file mode"} [:maybe :string]]
    [:op       {:description "ns-edit operation"} [:maybe [:enum "add-require" "remove-require" "rename-require" "add-import" "remove-import" "add-refer" "remove-refer"]]]
    [:ns       {:optional true :description "Namespace to require (ensure-require) or to analyze for extraction candidates (suggest-extraction)"} [:maybe :string]]
    [:as       {:optional true :description "Alias for :as (ensure-require)"} [:maybe :string]]
    [:refer    {:optional true :description "Symbol names for :refer"} [:maybe [:vector [:maybe :string]]]]
    [:new-ns   {:optional true :description "Renamed namespace (ns-edit)"} [:maybe :string]]
    [:new-as   {:optional true :description "Renamed alias (ns-edit)"} [:maybe :string]]
    [:symbol   {:optional true :description "Symbol for ns-edit refer ops; [action_plan split-rebound-symbol] rebound binding name"} [:maybe :string]]
    [:class    {:optional true :description "FQ class for ns-edit import ops"} [:maybe :string]]
    [:preview? {:optional true :description "Dry-run mode"} [:maybe :boolean]]]

   ;; ---- family: action-misc ----
   :carto/action-plan-args
   [:map {:closed false}
    [:verb {:optional true :description "[action_plan] Semantic refactor intent verb"}
     [:maybe [:enum "make-pure" "move-form" "extract-effect-to-boundary" "rename-symbol" "inline-form" "let-ok->fsm-pipeline" "extract-stage" "split-rebound-symbol" "infer-coeffects-map" "pipeline-stage-vector" "refactor-pipeline-red-green"]]]
    [:qn {:optional true :description "Qualified name ns/fn-name — canonical identifier across carto commands (read-form, write-form, delete-form, rename-symbol, carto_definition, carto_callers, carto_callees, carto_implements, fn, impact)"} [:maybe :string]]
    [:proposed {:optional true :description "[action_plan] Rewritten form body (the agent's proposed code) for make-pure / extract-effect-to-boundary"} [:maybe :string]]
    [:cut-point {:optional true :description "[action_plan extract-stage] Nonempty vector of zero-based non-trivia child indices from the outer form; used when :proposed is absent."}
     [:maybe [:vector {:min 1} [:int {:min 0}]]]]
    [:cut-end {:optional true :description "[action_plan extract-stage] Last sibling index of a range cut: lifts the contiguous body forms from :cut-point's last index through this one."}
     [:maybe [:int {:min 0}]]]
    [:cuts {:optional true :description "[action_plan extract-stage] Several cuts, each {:cut-point [..] :cut-end? n}, applied in order; each path addresses the source the earlier cuts left. Wins over :cut-point."}
     [:maybe [:vector [:map [:cut-point [:vector {:min 1} [:int {:min 0}]]] [:cut-end {:optional true} [:int {:min 0}]]]]]]
    [:cut-plan {:optional true :description "[action_plan extract-stage] The planner's measure of the cuts ({:shape :before :after :lifted-lines :low-value?}), echoed on the plan."}
     [:maybe :map]]
    [:scope {:optional true :description "Project scope: a project-id OR an absolute path. REQUIRED for scan/auto/sync (they refuse to silently scan the server cwd). Optional for queries (defaults to cwd-derived). Use 'scopes' for a multi-project scan."} [:maybe :string]]
    [:target-file {:optional true :description "Target file path for extract-namespace"} [:maybe :string]]
    [:boundary-ns {:optional true :description "[action_plan extract-effect-to-boundary] Namespace the hoisted (effectful) form moves to — resolved to its file as the insert target"} [:maybe :string]]
    [:boundary-body {:optional true :description "[action_plan extract-effect-to-boundary] Source text of the hoisted form to insert into boundary-ns"} [:maybe :string]]
    [:effects {:optional true :description "[action_plan extract-effect-to-boundary] Effect tags being hoisted out (e.g. state|io|clock|network)"} [:maybe [:vector [:maybe :string]]]]
    [:new-name {:optional true :description "New short name for rename-symbol"} [:maybe :string]]
    [:stage-name {:optional true :description "[action_plan extract-stage] Generated stage function name"} [:maybe :string]]
    [:symbol {:optional true :description "Symbol for ns-edit refer ops; [action_plan split-rebound-symbol] rebound binding name"} [:maybe :string]]
    [:helper-name {:optional true :description "[action_plan split-rebound-symbol] Generated helper function name"} [:maybe :string]]
    [:stage-prefix {:optional true :description "[action_plan pipeline-stage-vector] Namespace prefix for stage ids"} [:maybe :string]]
    [:verbosity {:optional true :description "[action_plan] How much of the derived before/after :diff-preview to return: summary (counts only, no diff), diff (default, about 4000 chars) or full (the file-diff ceiling). A cut diff states how many chars it dropped."} [:maybe [:enum "summary" "diff" "full"]]]]

   :carto/refactor-queue-args
   [:map {:closed false}
    [:scope {:optional true :description "Project scope: a project-id OR an absolute path. REQUIRED for scan/auto/sync (they refuse to silently scan the server cwd). Optional for queries (defaults to cwd-derived). Use 'scopes' for a multi-project scan."} [:maybe :string]]
    [:limit {:optional true :description "[refactor-queue] Hotspot rows to plan, by score. This command's default is 5 and its cap 10, not the shared default of 50."} [:maybe [:or :int :string]]]
    [:deadline-ms {:optional true :description "[refactor-queue] Wall-clock budget for the whole call in ms: default 60000, capped at 110000. A row not reached in time is answered as skipped; a row still planning when it runs out is answered as timeout."} [:maybe [:or :int :string]]]
    [:plannable {:optional true :description "[refactor-queue] true keeps only hotspot rows whose proposal carries a formula smell."} [:maybe [:or :boolean :string]]]]

   :carto/action-commit-args
   [:map {:closed false} [:verdict-id {:optional true, :description "[action_commit] The capability token returned by action_plan"} [:maybe :string]]]

   :carto/action-undo-args
   [:map {:closed false} [:scope {:optional true, :description "Project scope: a project-id OR an absolute path. REQUIRED for scan/auto/sync (they refuse to silently scan the server cwd). Optional for queries (defaults to cwd-derived). Use 'scopes' for multi-project scan."} [:maybe :string]]]

   :carto/action-redo-branches-args
   [:map {:closed false} [:scope {:optional true, :description "Project scope: a project-id OR an absolute path. REQUIRED for scan/auto/sync (they refuse to silently scan the server cwd). Optional for queries (defaults to cwd-derived). Use 'scopes' for multi-project scan."} [:maybe :string]]]

   :carto/action-redo-to-args
   [:map {:closed false} [:commit-id {:optional true, :description "[action_redo_to / action_checkout] Target ActionCommit id — a redo candidate (action_redo_to) or any commit on the undo-tree to reconstruct the workspace at (action_checkout)"} [:maybe :string]] [:scope {:optional true, :description "Project scope: a project-id OR an absolute path. REQUIRED for scan/auto/sync (they refuse to silently scan the server cwd). Optional for queries (defaults to cwd-derived). Use 'scopes' for multi-project scan."} [:maybe :string]]]

   :carto/action-checkout-args
   [:map {:closed false} [:commit-id {:optional true, :description "[action_redo_to / action_checkout] Target ActionCommit id — a redo candidate (action_redo_to) or any commit on the undo-tree to reconstruct the workspace at (action_checkout)"} [:maybe :string]] [:scope {:optional true, :description "Project scope: a project-id OR an absolute path. REQUIRED for scan/auto/sync (they refuse to silently scan the server cwd). Optional for queries (defaults to cwd-derived). Use 'scopes' for multi-project scan."} [:maybe :string]]]

   :carto/action-log-args
   [:map {:closed false}]

   :carto/action-head-args
   [:map {:closed false}]
   ;; multi: the batch verb. :closed false on purpose — every OTHER param the
   ;; caller sends is a SHARED DEFAULT forwarded to each op, so the schema
   ;; cannot enumerate them without enumerating all 77 commands' params.
   :carto/multi-args
   [:map {:closed false}
    [:ops {:optional true
           :description (str "REQUIRED. The ops to run, as a vector of op-specs. Three spellings: "
                             "a map {:command \"read-form\" :qn \"a/b\"}, a vector "
                             "[\"read-form\" {:qn \"a/b\"}], or a bare command string \"patterns-list\". "
                             "May also arrive as SOURCE TEXT, read as EDN or as JSON. Cap 50; "
                             "multi cannot nest. Every other top-level param of the multi call is a "
                             "SHARED DEFAULT merged UNDER each op, so :scope is written once for the "
                             "batch and an op may still override it. A param string "
                             "\"$ref:$0.dot.path\" resolves against an earlier op's decoded payload "
                             "($0 alone is that whole payload).")}
     [:maybe [:or :string [:sequential :any]]]]
    [:strategy {:optional true
                :description (str "How the batch executes: \"sequential\" (default, order preserved) "
                                  "or \"parallel\". An unregistered name is REFUSED loudly and the "
                                  "batch runs sequentially — never a silent downgrade.")}
     [:maybe [:or :string :keyword]]]
    [:parallel? {:optional true
                 :description (str "Legacy spelling of strategy=parallel. Fans a read-only, ref-free "
                                   "batch out; REFUSED (loudly, batch still runs sequentially) for a "
                                   "batch that writes or uses $refs, because order is load-bearing "
                                   "for a write and a ref names an EARLIER op's result.")}
     [:maybe :boolean]]
    [:parallel_ {:optional true} [:maybe :boolean]]
    [:stop-on-error? {:optional true
                      :description (str "Halt after the first failing op; the response then carries "
                                        ":stopped-after and :not-run. Default false — every op runs "
                                        "and each row carries its own :ok?, :ms and payload.")}
     [:maybe :boolean]]
    [:stop_on_error_ {:optional true} [:maybe :boolean]]
    [:select {:optional true
              :description (str "Report only these paths of each op's payload, instead of the whole "
                                "thing. Same dot-path grammar as a $ref, so one notation addresses a "
                                "payload whether you feed it to a later op or report it, e.g. "
                                "[\"count\" \"results.0.qn\"]. A `*` segment (select only, never $ref) "
                                "fans out over a list: \"results.*.qn\" is every result's qn. "
                                "A single string is one path. Works as a "
                                "SHARED DEFAULT (narrow every op at once) or per-op. The row's "
                                ":result becomes a map keyed by the path strings you wrote, plus "
                                ":selected and, for any path that did not resolve, :select-missed. "
                                "Projection is applied at REPORT time only: a $ref in a later op "
                                "still reads the FULL payload, and a FAILED op is never projected "
                                "because its payload is the diagnostic. This is the lever that makes "
                                "a wide batch cheap - an unprojected batch inlines every op's whole "
                                "payload.")}
     [:maybe [:or :string [:sequential :string]]]]
    [:concurrency {:optional true
                   :description "Parallel fan-out width (default 4). Ignored by the sequential strategy."}
     [:maybe [:or :int :string]]]
    [:scope {:optional true
             :description (str "Shared default forwarded to every op. multi is NOT scope-enriched "
                               "from the server cwd: a derived scope would be laundered into every "
                               "op, including a write, whose explicit-scope guard would then be "
                               "satisfied by a scope the caller never named. Each op is enriched "
                               "per-op, exactly as a lone op is.")}
     [:maybe :string]]]


   :carto/datalog-args
   [:map {:closed false} [:datalog {:optional true} (wire/edn-param {:description "[datalog/q] Read-only Datalog query over the :carto code-graph slot (730k+ KG edges). Mutating syntax (:db/add, :db/retract, :db.fn/*) is rejected; as-of is rejected (carto is non-temporal — use kg/datalog for bitemporal). Also accepted under :query and :datalog_query. REPL parity: hive-carto.cartography.query.datalog/query-carto-datalog." :example "[:find ?qn :where [?e :form/qn ?qn]]"})] [:datalog_query {:optional true} (wire/edn-param {:description "[datalog/q] snake_case alias for :datalog." :example "[:find ?qn :where [?e :form/qn ?qn]]"})] [:query {:optional true} (wire/edn-param {:description "[datalog/q] Also accepted as the Datalog source (alias for :datalog). NB: on the OTHER carto ops (semantic-grep, carto_multi_search) :query is a natural-language string." :example "[:find ?qn :where [?e :form/qn ?qn]]"})] [:inputs {:optional true} (wire/edn-param {:description "[datalog/q] Extra Datalog inputs bound after the DB in the query's :in clause." :example "[\"hive-mcp\" 42]"})] [:as-of {:optional true, :description "[datalog/q] Point-in-time selector: a tx-id (long) or ISO-8601 timestamp. The :carto slot is non-temporal and refuses it; only a bitemporal slot answers."} [:maybe :any]] [:as_of {:optional true} [:maybe :any]] [:limit {:optional true, :description "Max results (default 50; datalog/q default 1000)"} [:maybe [:or :int :string]]] [:scope {:optional true, :description "Project scope: a project-id OR an absolute path. REQUIRED for scan/auto/sync (they refuse to silently scan the server cwd). Optional for queries (defaults to cwd-derived). Use 'scopes' for multi-project scan."} [:maybe :string]]]

   :carto/q-args
   [:map {:closed false} [:datalog {:optional true} (wire/edn-param {:description "[datalog/q] Read-only Datalog query over the :carto code-graph slot (730k+ KG edges). Mutating syntax (:db/add, :db/retract, :db.fn/*) is rejected; as-of is rejected (carto is non-temporal — use kg/datalog for bitemporal). Also accepted under :query and :datalog_query. REPL parity: hive-carto.cartography.query.datalog/query-carto-datalog." :example "[:find ?qn :where [?e :form/qn ?qn]]"})] [:datalog_query {:optional true} (wire/edn-param {:description "[datalog/q] snake_case alias for :datalog." :example "[:find ?qn :where [?e :form/qn ?qn]]"})] [:query {:optional true} (wire/edn-param {:description "[datalog/q] Also accepted as the Datalog source (alias for :datalog). NB: on the OTHER carto ops (semantic-grep, carto_multi_search) :query is a natural-language string." :example "[:find ?qn :where [?e :form/qn ?qn]]"})] [:inputs {:optional true} (wire/edn-param {:description "[datalog/q] Extra Datalog inputs bound after the DB in the query's :in clause." :example "[\"hive-mcp\" 42]"})] [:as-of {:optional true, :description "[datalog/q] Point-in-time selector: a tx-id (long) or ISO-8601 timestamp. The :carto slot is non-temporal and refuses it; only a bitemporal slot answers."} [:maybe :any]] [:as_of {:optional true} [:maybe :any]] [:limit {:optional true, :description "Max results (default 50; datalog/q default 1000)"} [:maybe [:or :int :string]]] [:scope {:optional true, :description "Project scope: a project-id OR an absolute path. REQUIRED for scan/auto/sync (they refuse to silently scan the server cwd). Optional for queries (defaults to cwd-derived). Use 'scopes' for multi-project scan."} [:maybe :string]]]

   :carto/run-tests-args
   [:map {:closed false} [:namespace {:optional true, :description "Namespace name (for ns/fn/impact; run-tests: single test ns to run)"} [:maybe :string]] [:dir {:optional true, :description "[run-tests] Test root dir (abs or project-relative) — runs all *-test nses under it"} [:maybe :string]] [:directory {:optional true, :description "Absolute path to the project dir for scan/auto/sync. Alternative to :scope when you have a path, not a project-id — resolved to a project-id via .hive-project.edn (walk-up). Satisfies the explicit-scope requirement for index commands."} [:maybe :string]] [:scope {:optional true, :description "Project scope: a project-id OR an absolute path. REQUIRED for scan/auto/sync (they refuse to silently scan the server cwd). Optional for queries (defaults to cwd-derived). Use 'scopes' for multi-project scan."} [:maybe :string]] [:preview? {:optional true, :description "Dry-run mode"} [:maybe :boolean]]]

   :carto/recipe-args
   [:map {:closed false} [:recipe {:optional true, :description "Recipe name for recipe command (e.g. try-catch-to-hive-dsl)"} [:maybe :string]] [:file {:optional true, :description "Absolute file path for single-file mode"} [:maybe :string]] [:paths {:optional true, :description "File/directory paths"} [:maybe [:vector [:maybe :string]]]] [:min-confidence {:optional true, :description "Skip matches below this confidence (0.0-1.0, default: 0.0)"} [:maybe [:or :int :double :string]]] [:apply? {:optional true} [:maybe :boolean]] [:apply_ {:optional true, :description "When true, run full recipe pipeline (group → review → apply)"} [:maybe :boolean]] [:review-threshold {:optional true, :description "Confidence threshold for auto-approve in recipe pipeline (default: 0.85)"} [:maybe [:or :int :double :string]]] [:preview? {:optional true, :description "Dry-run mode"} [:maybe :boolean]] [:preview_ {:optional true} [:maybe :boolean]] [:required-tier {:optional true, :description "[recipe] Certificate tier the refactor must discharge before it may be APPLIED: none|structural|malli|typed|generative|proof (default: none). When the achieved tier falls short, the apply is REFUSED — never silently downgraded. Every response carries :certificate."} [:maybe [:enum "none" "structural" "malli" "typed" "generative" "proof"]]] [:required_tier {:optional true, :description "snake_case alias for required-tier"} [:maybe [:enum "none" "structural" "malli" "typed" "generative" "proof"]]]]

   ;; Formula MCP trust boundary: requests may select work and strengthen
   ;; obligations. Certificates, observed coverage/results, and executable hooks
   ;; are runtime-owned and therefore absent from this closed schema.
   :carto/formula-args
   [:map {:closed true}
    [:action {:optional true
              :description "Formula authoring: list (registered ids + proof status), get (one entry by formula id), add (register the EDN entry in edn as unproven and write it to .carto/formulas-pending/ for review). Omit to plan/certify."}
     [:maybe [:enum "list" "get" "add"]]]
    [:edn {:optional true
           :description "[add] The formula entry as EDN source text, validated by registry/parse-entry."}
     [:maybe :string]]
    [:formula {:optional true
               :description "Blueprint formula id: dip-port or multi-dispatch."}
     [:maybe :string]]
    [:mode {:optional true
            :description "Formula planning mode."}
     [:maybe [:enum "greenfield" "brownfield"]]]
    [:bindings {:optional true}
     [:and
      (wire/edn-param
       {:description "Explicit formula bindings."
        :example "{:base-ns \"acme.orders\" :port-name OrderStore}"})
      [:fn {:error/message "EDN must decode to a plain map"}
       formula-plain-edn-map-param?]]]
    [:facts {:optional true}
     [:and
      (wire/edn-param
       {:description "Planning facts for explicit selection."
        :example "{:carto/qns [\"acme.legacy/save!\"]}"})
      [:fn {:error/message "EDN must decode to a plain map"}
       formula-plain-edn-map-param?]]]
    [:smell {:optional true}
     [:and
      (wire/edn-param
       {:description "Detected-smell map for rule-chain selection."
        :example "{:smell/kind :case-on-kind :dispatch-key :kind}"})
      [:fn {:error/message "EDN must decode to a plain map"}
       formula-plain-edn-map-param?]]]
    [:threshold {:optional true
                 :description "Rule-selection confidence threshold in [0,1]."}
     [:maybe [:or [:int {:min 0 :max 1}]
                  [:double {:min 0.0 :max 1.0}]]]]
    [:scope {:optional true
             :description "Project scope used to materialize and verify the formula patch."}
     [:maybe :string]]
    [:preview? {:optional true
                :description "Preview plan and certificate without mutation (default true)."}
     [:maybe :boolean]]
    [:apply? {:optional true
              :description "Request transactional apply; certificate gates remain authoritative."}
     [:maybe :boolean]]
    [:required-tier {:optional true
                     :description "Minimum certificate tier; none is intentionally not caller-selectable."}
     [:maybe [:enum "structural" "malli" "typed" "generative" "proof"]]]
    [:post-tier {:optional true
                 :description "Post-apply certificate tier the request demands. Folded with the formula's own declared post-tier by strongest-tier, so a caller can only STRENGTHEN the obligation — passing a weaker tier (including \"none\") leaves the declared one standing."}
     [:maybe [:enum "none" "structural" "malli" "typed" "generative" "proof"]]]
    [:required-facets {:optional true}
     [:and
      (wire/edn-param
       {:description "Additional required test facets."
        :example "#{:test/property :test/mutation}"})
      [:fn {:error/message "EDN must decode to a set of qualified keywords"}
       formula-facets-param?]]]
    [:verification {:optional true
                    :description "Closed behavioral-verification input. Runtime evidence and callbacks are forbidden."}
     [:maybe
      [:map {:closed true}
       [:samples-by-qn
        {:optional true
         :description "Qualified function name to plain JSON argument-vector samples."}
        [:map-of :string
         [:vector
          [:vector
           [:and
            :any
            [:fn {:error/message "plain data required"}
             formula-plain-data?]]]]]]]]]]

   :carto/recipe-list-args
   [:map {:closed false}]

   :carto/patterns-list-args
   [:map {:closed false}]

   :carto/ask-args
   [:map {:closed false}
    [:question {:optional true
                :description "[ask] One question, modality auto-picked: a saved-pattern keyword (\":silent-catch\"), an s-expression template (\"(swap! ?a ?f ?&args)\"), a \"ns/name\" for its definition and edges, or plain prose for a multi-modal search. The chosen :modality comes back with the answer. REPL parity: hive-carto.cartography.q/ask."}
     [:maybe :string]]
    [:scope {:optional true :description "Project scope: a project-id OR an absolute path. REQUIRED for scan/auto/sync (they refuse to silently scan the server cwd). Optional for queries (defaults to cwd-derived). Use 'scopes' for multi-project scan."} [:maybe :string]]
    [:limit {:optional true :description "Max results (default 50; datalog/q default 1000)"} [:maybe [:or :int :string]]]]

   :carto/understand-args
   [:map {:closed false}
    [:sample {:optional true
              :description "[understand] EDN source for a VECTOR OF ARGUMENT VECTORS, e.g. \"[[1 2] [3 4]]\". Supplying it INVOKES the function once per entry under a runtime-trace recorder and reports observed argument/return shapes plus an error rate. Omit it and nothing is invoked — understand does not run a function it was only asked to explain."}
     [:maybe :string]]
    [:scope {:optional true :description "Project scope: a project-id OR an absolute path. REQUIRED for scan/auto/sync (they refuse to silently scan the server cwd). Optional for queries (defaults to cwd-derived). Use 'scopes' for multi-project scan."} [:maybe :string]]]

   :carto/patterns-run-args
   [:map {:closed false}
    [:pattern-key {:optional true
                   :description "[patterns-run] Saved pattern key from the named-pattern library (patterns-list enumerates them), e.g. \"silent-catch\", \"closed-dispatch\", \"timbre-direct-require\". REPL parity: hive-carto.cartography.q/pattern."}
     [:maybe :string]]
    [:scope {:optional true :description "Project scope: a project-id OR an absolute path. REQUIRED for scan/auto/sync (they refuse to silently scan the server cwd). Optional for queries (defaults to cwd-derived). Use 'scopes' for multi-project scan."} [:maybe :string]]
    [:limit {:optional true :description "Max results (default 50; datalog/q default 1000)"} [:maybe [:or :int :string]]]]

   :carto/carto-detect-args
   [:map {:closed false}
    [:detector {:optional true :description "Detector key for carto_detect (registered via hive-carto.cartography.detectors.core/register!)"} [:maybe :string]]
    [:scope {:optional true :description "Project scope: a project-id OR an absolute path. REQUIRED for scan/auto/sync (they refuse to silently scan the server cwd). Optional for queries (defaults to cwd-derived). Use 'scopes' for multi-project scan."} [:maybe :string]]
    [:limit {:optional true :description "Max results (default 50; datalog/q default 1000)"} [:maybe [:or :int :string]]]
    [:min-confidence {:optional true :description "Skip matches below this confidence (0.0-1.0, default: 0.0)"} [:maybe [:or :int :double :string]]]
    [:rank-by {:optional true :description "Primary ranking key for carto_detect. Omit to use the detector's default. confidence or score, or a metric a row carries under :metrics (complexity: cyclomatic, nesting-depth, arity, body-loc, rebinding), ranked descending before the limit."} [:maybe [:enum "confidence" "score" "cyclomatic" "nesting-depth" "arity" "body-loc" "rebinding"]]]
    [:rank_by {:optional true :description "JSON-safe alias for rank-by on carto_detect."} [:maybe [:enum "confidence" "score" "cyclomatic" "nesting-depth" "arity" "body-loc" "rebinding"]]]
    [:include-worktrees {:optional true :description "Keep rows from worktree copies below the scope root (.worktrees, .claude/worktrees, *-wt directories). Default false: they are dropped and counted under :dropped :worktree-copies."} [:maybe [:or :boolean :string]]]
    [:exclude-tests {:optional true :description "Drop rows from test code (test/, tests/, test-* directories, *_test files), counted under :dropped :tests. Default false."} [:maybe [:or :boolean :string]]]
    [:scopes {:optional true :description "[body-dup] Scopes (project-ids or absolute paths) to cluster duplicates across; rows then come from every one of them."} [:maybe [:vector [:maybe :string]]]]
    [:min-loc {:optional true :description "[body-dup] Shortest defn body, in lines, that can join a duplicate cluster (default 5)."} [:maybe [:or :int :string]]]
    [:max-members {:optional true :description "[body-dup] Members listed per cluster row (default 10); the rest are counted under :more."} [:maybe [:or :int :string]]]
    [:paths {:optional true :description "File/directory paths"} [:maybe [:vector [:maybe :string]]]]
    [:qn {:optional true :description "Qualified name ns/fn-name — canonical identifier across carto commands (read-form, write-form, delete-form, rename-symbol, carto_definition, carto_callers, carto_callees, carto_implements, fn, impact)"} [:maybe :string]]]

   :carto/carto-detect-list-args
   [:map {:closed false}]

   :carto/speculate-branches-args
   [:map {:closed false} [:branches {:optional true, :description "[speculate-branches] Candidate branches, each {:id str :label str? :ops [op-spec ...]} with the refactor-tx op vocabulary."} [:maybe [:vector :any]]] [:probes {:optional true, :description "[speculate-branches] Probe ids scoring each branch, e.g. :probe/preserve-return-shape."} [:maybe [:vector :any]]] [:weights {:optional true, :description "[speculate-branches] Map of probe id to weight (default 1.0) in the branch's weighted score."} [:maybe :any]] [:allow-failures? {:optional true, :description "[speculate-branches] Let a branch with a failing probe still win; by default it is disqualified."} [:maybe :boolean]] [:allow_failures {:optional true} [:maybe :boolean]] [:scope {:optional true, :description "Project scope: a project-id OR an absolute path. REQUIRED for scan/auto/sync (they refuse to silently scan the server cwd). Optional for queries (defaults to cwd-derived). Use 'scopes' for multi-project scan."} [:maybe :string]] [:apply? {:optional true} [:maybe :boolean]] [:apply_ {:optional true} [:maybe :boolean]] [:preview? {:optional true} [:maybe :boolean]] [:preview_ {:optional true} [:maybe :boolean]] [:samples-by-qn {:optional true, :description "[speculate-branches] Map of qn to argument-vector samples the behavioural probe replays before and after each branch."} [:maybe :any]] [:samples_by_qn {:optional true} [:maybe :any]] [:epsilon {:optional true, :description "[speculate-branches] Floating-point tolerance for the behavioural comparison."} [:maybe [:or :int :double :string]]] [:skip-qns {:optional true} [:maybe [:vector [:maybe :string]]]] [:skip_qns {:optional true} [:maybe [:vector [:maybe :string]]]] [:return-shape {:optional true, :description "[speculate-branches] {:before keys :after keys} for :probe/preserve-return-shape; the -before/-after params override each side."} [:maybe :any]] [:return_shape {:optional true} [:maybe :any]] [:return-shape-before {:optional true, :description "[speculate-branches] Public return key set before the change, for :probe/preserve-return-shape."} [:maybe :any]] [:return_shape_before {:optional true} [:maybe :any]] [:return-shape-after {:optional true, :description "[speculate-branches] Public return key set after the change, for :probe/preserve-return-shape."} [:maybe :any]] [:return_shape_after {:optional true} [:maybe :any]]]

   :carto/carto-verify-isomorphism-args
   [:map {:closed false} [:pre-graph {:optional true, :description "Pre-refactor edge snapshot for verify_isomorphism"} [:maybe [:vector [:map-of :any :any]]]] [:changed-files {:optional true, :description "Mutated files for verify_isomorphism"} [:maybe [:vector [:maybe :string]]]] [:scope {:optional true, :description "Project scope: a project-id OR an absolute path. REQUIRED for scan/auto/sync (they refuse to silently scan the server cwd). Optional for queries (defaults to cwd-derived). Use 'scopes' for multi-project scan."} [:maybe :string]] [:skip-rescan? {:optional true, :description "Skip KG rescan in verify_isomorphism"} [:maybe :boolean]]]

   :carto/try-finally-scan-args
   [:map {:closed false} [:file {:optional true, :description "Absolute file path for single-file mode"} [:maybe :string]]]

   :carto/mutants-args
   [:map {:closed false}
    [:file {:optional true, :description "Absolute file path for single-file mode"} [:maybe :string]]
    [:ns {:optional true, :description "[mutants] Namespace whose source file to mutate, resolved under :scope; alternative to :file."} [:maybe :string]]
    [:scope {:optional true, :description "Project scope: a project-id OR an absolute path. REQUIRED for scan/auto/sync (they refuse to silently scan the server cwd). Optional for queries (defaults to cwd-derived). Use 'scopes' for multi-project scan."} [:maybe :string]]
    [:qn {:optional true, :description "Qualified name ns/fn-name — canonical identifier across carto commands (read-form, write-form, delete-form, rename-symbol, carto_definition, carto_callers, carto_callees, carto_implements, fn, impact)"} [:maybe :string]]
    [:operators {:optional true, :description "[mutants] Mutation operator names to generate, e.g. [\"flip-comparison\" \"return-nil\"]; all registered operators when absent. An unknown name is refused, listing the known ones."} [:maybe [:or [:vector :string] :string]]]
    [:limit {:optional true :description "[mutants] Max mutants answered (default 200); :total and :truncated? report what the limit cut."} [:maybe [:or :int :string]]]]

   :carto/kg-rewrite-paths-args
   [:map {:closed false} [:from {:optional true} [:maybe :string]] [:to {:optional true} [:maybe :string]] [:scope {:optional true, :description "Project scope: a project-id OR an absolute path. REQUIRED for scan/auto/sync (they refuse to silently scan the server cwd). Optional for queries (defaults to cwd-derived). Use 'scopes' for multi-project scan."} [:maybe :string]] [:dry-run? {:optional true} [:maybe :boolean]] [:entry-limit {:optional true} [:maybe [:or :int :string]]]]

   ;; ---- family: refactor ----
   :carto/refactor-tx-args
   [:map {:closed false} [:ops {:description "[refactor-tx] Vec of op-spec maps. Each: {:op kw, ...}. Variants: :write-form/:replace-form (qn, new-body, [file]), :insert-form (file, body, [after|before] or [qn + position after|before]); :write-form with :position after|before inserts instead of replacing, :delete-form (qn, [file, target-line]), :create-file (file, ns-form|content), :add-require (file, ns, [as|alias], [refer]), :remove-require (file, ns), :alias-def (file, name, target-qn, [visibility, anchor-before]), :insert-declare (file, names, [after-ns?]), :edn-assoc-in (.edn file, key-path vector, new-body), :edn-dissoc-in (.edn file, key-path vector). Order-significant — atomic execution: any failure rolls back every touched file. Text ops, run as a transaction of their own (never mixed with the variants above): :raw-splice (file, new-text, and line-range {:start {:line :col} :end {:line :col}} | byte-range {:start :end} | flat start-line/start-col/end-line/end-col/start-byte/end-byte), :find-replace (file, find, replace, [expect, default 1]), :coll-insert (file, name|qn, element, [coll-path, index]). Every text op's coordinates and match count address the file's bytes as the EARLIER ops of the same tx left them. Answer: ONE ActionCommit for all files (one action_undo restores them), :files-changed, :results, :stages; a plan failure writes nothing; a write or journal failure whose rollback also fails answers :applied? true with :files-left-modified."} [:maybe [:vector :map]]] [:scope {:optional true, :description "Project scope: a project-id OR an absolute path. REQUIRED for scan/auto/sync (they refuse to silently scan the server cwd). Optional for queries (defaults to cwd-derived). Use 'scopes' for multi-project scan."} [:maybe :string]] [:preview? {:optional true, :description "Dry-run mode"} [:maybe :boolean]] [:verify-load? {:optional true, :description "[refactor-tx] After a successful edit, reload each changed file in the live JVM to confirm it compiles; attaches :load-verify {:load-ok? :load-results [{:file :status :error :cause}]}. Surfaces CompilerExceptions the nREPL bridge swallows. Default off."} [:maybe :boolean]] [:repair-aliases? {:optional true, :description "[refactor-tx] With verify_load?: when a reload is refused because an alias of the reloaded namespace still points at another namespace, ns-unalias that one stale alias and retry the load once. No namespace is removed; a failed retry puts the alias back; :alias-repair in the load result reports it. Default off: the failure carries :alias-conflict with the exact repair form."} [:maybe :boolean]] [:rollback-on-load-fail? {:optional true, :description "[refactor-tx] When verify_load? and a reloaded file fails to compile, restore the snapshot (roll back the whole tx) and return :load-verify-failed. Default off."} [:maybe :boolean]] [:allowed-new-edges {:optional true, :description "[refactor-tx] Declared intentional new call edges, each {:from qn :to qn} or {:caller qn :callee qn}. A foreign-tier op may also carry :rel (\"calls\", \"inherits\", \"usage\", \"defines-method\")."} [:maybe [:vector :map]]] [:allowed-removed-edges {:optional true, :description "[refactor-tx] Declared intentional REMOVED edges, spelled like :allowed-new-edges. Needed by any op that drops a dependency: re-pointing a field off a concrete type orphans an import, and removing the orphaned import removes the call edge that reached through it. Without this the foreign iso-gate refuses every such transaction, so the whole :edit-imports class is unreachable."} [:maybe [:vector :map]]] [:allowed-missing-requires {:optional true, :description "[refactor-tx] Missing-require waivers for the iso-gate, each {:ns caller-ns :needs callee-ns} — for dynamic-dispatch callers (requiring-resolve var-maps) the require scanner cannot see. Unwaived pairs still fail as :iso/missing-require. Sibling: :allowed-orphaned-reexports waives an orphaned re-export the op itself MINTED (extract-namespace's :alias-mode :def-private back-compat defs declare their own); each entry is a qn string or {:qn qn}, and undeclared orphans still fail as :iso/orphaned-reexport."} [:maybe [:vector :map]]]]

   :carto/rewrite-args
   [:map {:closed false} [:pattern {:description "Clojure source text of a structural pattern"} [:maybe :string]] [:to {:description "[rewrite] Substitution template — Clojure source text using the same ?vars as `pattern`. Example: \"(reset-vals! ?a ?expr)\""} [:maybe :string]] [:scope {:optional true, :description "Project scope: a project-id OR an absolute path. REQUIRED for scan/auto/sync (they refuse to silently scan the server cwd). Optional for queries (defaults to cwd-derived). Use 'scopes' for multi-project scan."} [:maybe :string]] [:preview? {:optional true, :description "Dry-run mode"} [:maybe :boolean]] [:in-file {:optional true, :description "[rewrite] Glob like \"*.clj\" to filter files. Alternative to :paths."} [:maybe :string]] [:paths {:optional true, :description "File/directory paths"} [:maybe [:vector [:maybe :string]]]] [:ns-in {:optional true, :description "[rewrite] Whitelist set/vec of ns names. Files outside this set are skipped."} [:maybe [:or [:set :any] [:sequential :any]]]] [:ns-not-in {:optional true, :description "[rewrite] Blacklist set/vec of ns names. Files matching are skipped (test, fixtures, etc.)."} [:maybe [:or [:set :any] [:sequential :any]]]] [:skip-qns {:optional true, :description "[rewrite] Qualified names this rewrite must NEVER edit. Enforced per form at the point the edit is produced, and reported under :skipped with what it would have replaced, so a skipped qn can never appear under :hits."} [:maybe [:vector [:maybe :string]]]] [:skip_qns {:optional true, :description "snake_case alias for :skip-qns."} [:maybe [:vector [:maybe :string]]]] [:ensure-require {:optional true, :description "[rewrite] Vec of {:ns string :as string-or-nil} or ns-symbols/strings. Adds required namespace(s) to every file that received a rewrite hit."} [:maybe [:sequential :any]]] [:all-files? {:optional true} [:maybe :boolean]] [:skip-verify? {:optional true, :description "[rewrite] Skip the isomorphism gate on apply: run the edit-script transaction WITHOUT verifying the call graph survived it. For a pure symbol substitution that cannot move an edge, and the escape hatch when the stored graph is stale. Accepts \"true\" as well as true."} [:maybe [:or :boolean :string]]] [:verify? {:optional true, :description "[rewrite] Explicit false is the same iso-gate opt-out as skip-verify? true; absent leaves the gate ON. Accepts \"false\" as well as false. The gate only runs on an apply that carries a :scope."} [:maybe [:or :boolean :string]]]]

   :carto/extract-namespace-args
   [:map {:closed false} [:source-qns {:description "Qualified names for extract-namespace"} [:maybe [:vector [:maybe :string]]]] [:target-ns {:description "Target namespace"} [:maybe :string]] [:target-file {:optional true, :description "Target file path for extract-namespace"} [:maybe :string]] [:visibility {:optional true, :description "Visibility filter (public|private)"} [:maybe [:enum "public" "private"]]] [:alias-mode {:optional true, :description "Alias mode for extract-namespace (def-private|none)"} [:maybe :string]] [:scope {:optional true, :description "Project scope: a project-id OR an absolute path. REQUIRED for scan/auto/sync (they refuse to silently scan the server cwd). Optional for queries (defaults to cwd-derived). Use 'scopes' for multi-project scan."} [:maybe :string]] [:preview? {:optional true, :description "Dry-run mode"} [:maybe :boolean]]]

   :carto/extract-helper-args
   [:map {:closed false} [:target-ns {:description "[extract-helper] Namespace for new shared helper"} [:maybe :string]] [:target-file {:description "[extract-helper] Target source file for shared helper"} [:maybe :string]] [:helper-body {:description "[extract-helper] Full top-level helper form source"} [:maybe :string]] [:caller-rewrites {:description "[extract-helper] Caller rewrites: [{:qn string :file string :new-body string} ...]"} [:maybe [:vector :map]]] [:delete-qns {:description "[extract-helper] Local duplicate defs to remove: [{:qn string :file string} ...]"} [:maybe [:vector :map]]] [:require-as {:optional true, :description "[extract-helper] Optional require alias for target-ns"} [:maybe :string]] [:scope {:optional true, :description "Project scope for transaction verification"} [:maybe :string]] [:mode {:optional true, :description "[extract-helper] Execution mode: preview or apply; mode wins over preview?"} [:maybe [:enum "preview" "apply" "commit"]]] [:preview? {:optional true, :description "Preview full transaction without mutation"} [:maybe :boolean]] [:verify-load? {:optional true, :description "Reload changed files before accepting transaction"} [:maybe :boolean]] [:rollback-on-load-fail? {:optional true, :description "Roll back transaction when load verification fails"} [:maybe :boolean]]]

   :carto/rename-symbol-args
   [:map {:closed false} [:qn {:optional true, :description "Qualified name ns/fn-name — canonical identifier across carto commands (read-form, write-form, delete-form, rename-symbol, carto_definition, carto_callers, carto_callees, carto_implements, fn, impact)"} [:maybe :string]] [:function {:optional true, :description "DEPRECATED alias for qn. Accepted everywhere qn is, but prefer qn in new code"} [:maybe :string]] [:new-name {:description "New short name for rename-symbol"} [:maybe :string]] [:min-confidence {:optional true, :description "[rename-symbol, foreign tier] Grade (0.0-1.0) from which a site is renamed; default 0.9. Sites below it are answered under :left-alone. Without it, a write is refused (uncertain-sites) while such a site may be a use."} [:maybe [:or :int :double :string]]] [:scope {:optional true, :description "Project scope: a project-id OR an absolute path. REQUIRED for scan/auto/sync (they refuse to silently scan the server cwd). Optional for queries (defaults to cwd-derived). Use 'scopes' for multi-project scan."} [:maybe :string]] [:file {:optional true, :description "Absolute file path for single-file mode"} [:maybe :string]] [:preview? {:optional true, :description "Dry-run mode"} [:maybe :boolean]]]

   :carto/move-namespace-args
   [:map {:closed false} [:source-ns {:description "Original namespace for update_callers_requires"} [:maybe :string]] [:target-ns {:description "Target namespace"} [:maybe :string]] [:target-file {:optional true, :description "Target file path for extract-namespace"} [:maybe :string]] [:scope {:optional true, :description "Project scope: a project-id OR an absolute path. REQUIRED for scan/auto/sync (they refuse to silently scan the server cwd). Optional for queries (defaults to cwd-derived). Use 'scopes' for multi-project scan."} [:maybe :string]] [:directory {:optional true, :description "Absolute path to the project dir for scan/auto/sync. Alternative to :scope when you have a path, not a project-id — resolved to a project-id via .hive-project.edn (walk-up). Satisfies the explicit-scope requirement for index commands."} [:maybe :string]] [:preview? {:optional true, :description "Dry-run mode"} [:maybe :boolean]]]

   :carto/carto-move-forms-args
   [:map {:closed false} [:qns {:description "Qualified names for cut_edges/move_forms"} [:maybe [:vector [:maybe :string]]]] [:target-ns {:description "Target namespace"} [:maybe :string]] [:scope {:optional true, :description "Project scope: a project-id OR an absolute path. REQUIRED for scan/auto/sync (they refuse to silently scan the server cwd). Optional for queries (defaults to cwd-derived). Use 'scopes' for multi-project scan."} [:maybe :string]] [:preview? {:optional true, :description "Dry-run mode"} [:maybe :boolean]]]

   :carto/carto-cut-edges-args
   [:map {:closed false} [:qns {:description "Qualified names for cut_edges/move_forms"} [:maybe [:vector [:maybe :string]]]] [:scope {:optional true, :description "Project scope: a project-id OR an absolute path. REQUIRED for scan/auto/sync (they refuse to silently scan the server cwd). Optional for queries (defaults to cwd-derived). Use 'scopes' for multi-project scan."} [:maybe :string]]]

   :carto/carto-update-callers-requires-args
   [:map {:closed false} [:moved-qns {:description "Moved qualified names for update_callers_requires"} [:maybe [:vector [:maybe :string]]]] [:source-ns {:description "Original namespace for update_callers_requires"} [:maybe :string]] [:target-ns {:description "Target namespace"} [:maybe :string]] [:target-alias {:optional true, :description ":as alias for target-ns"} [:maybe :string]] [:scope {:optional true, :description "Project scope: a project-id OR an absolute path. REQUIRED for scan/auto/sync (they refuse to silently scan the server cwd). Optional for queries (defaults to cwd-derived). Use 'scopes' for multi-project scan."} [:maybe :string]] [:preview? {:optional true, :description "Dry-run mode"} [:maybe :boolean]] [:remove-source-if-unused? {:optional true, :description "Drop source-ns require when unused"} [:maybe :boolean]]]

   :carto/prune-requires-args
   [:map {:closed false} [:file {:description "Absolute file path for single-file mode"} [:maybe :string]] [:scope {:optional true, :description "Project scope: a project-id OR an absolute path. REQUIRED for scan/auto/sync (they refuse to silently scan the server cwd). Optional for queries (defaults to cwd-derived). Use 'scopes' for multi-project scan."} [:maybe :string]] [:preview? {:optional true, :description "Dry-run mode"} [:maybe :boolean]]]

   :carto/tidy-args
   [:map {:closed false}
    [:file {:optional true, :description "Absolute file path for single-file mode"} [:maybe :string]]
    [:scope {:optional true, :description "Project scope: a project-id OR an absolute path. REQUIRED for scan/auto/sync (they refuse to silently scan the server cwd). Optional for queries (defaults to cwd-derived). Use 'scopes' for multi-project scan."} [:maybe :string]]
    [:keep {:optional true, :description "[tidy] Vector of namespace strings tidy must NEVER remove — a waiver for dynamic-dispatch callers (requiring-resolve / runtime var-maps) that clj-kondo cannot see and would mis-report as unused."} [:maybe [:vector [:maybe :string]]]]
    [:preview? {:optional true, :description "Dry-run mode"} [:maybe :boolean]]]

   :carto/suggest-extraction-args
   [:map {:closed false} [:ns {:description "Namespace to require (ensure-require) or to analyze for extraction candidates (suggest-extraction)"} [:maybe :string]] [:scope {:optional true, :description "Project scope: a project-id OR an absolute path. REQUIRED for scan/auto/sync (they refuse to silently scan the server cwd). Optional for queries (defaults to cwd-derived). Use 'scopes' for multi-project scan."} [:maybe :string]] [:clusterer {:optional true, :description "Clustering algorithm: :connected-components | :ns-prefix | :greedy-cohesion | :label-propagation"} [:maybe :string]] [:scorer {:optional true, :description "Scorer algorithm: :coupling-ratio | :modularity"} [:maybe :string]] [:ranker {:optional true, :description "Ranker algorithm: :simple-cohesion | :pareto"} [:maybe :string]] [:namer {:optional true, :description "Namer algorithm: :longest-common-prefix"} [:maybe :string]] [:limit {:optional true, :description "Max results (default 50; datalog/q default 1000)"} [:maybe [:or :int :string]]] [:min-size {:optional true, :description "Minimum cluster size (default 3)"} [:maybe [:or :int :string]]] [:max-size {:optional true, :description "Maximum cluster size (default 12)"} [:maybe [:or :int :string]]]]

   :carto/delete-file-args
   [:map {:closed false}
    [:file {:optional true, :description "Absolute path to the source file to delete (delete-file)"} [:maybe :string]]
    [:i-mean-it {:optional true, :description "[delete-file] Explicit true to APPLY the delete + index reap; default (false) is a dry-run preview."} [:maybe :boolean]]
    [:keep-on-disk {:optional true, :description "[delete-file] Reap the carto index only, leave the file on disk (e.g. already git-rm'd — just clear its tombstones)."} [:maybe :boolean]]
    [:scope {:optional true, :description "Project scope: a project-id OR an absolute path. REQUIRED for scan/auto/sync (they refuse to silently scan the server cwd). Optional for queries (defaults to cwd-derived). Use 'scopes' for multi-project scan."} [:maybe :string]]]

   :carto/edn-edit-args
   [:map {:closed false}
    [:file {:optional true, :description "Path to a .edn config file (deps.edn/bb.edn/tests.edn) for edn-edit"} [:maybe :string]]
    [:edn-op {:optional true, :description "[edn-edit] Operation: raw (literal text) | get (parsed value at key-path) | assoc-in (set key-path to new-body value) | dissoc-in (remove key-path). Default raw."} [:maybe [:enum "raw" "get" "assoc-in" "dissoc-in"]]]
    [:key-path {:optional true, :description "[edn-edit] Vector of edn-read path segments addressing a nested value, e.g. [\":aliases\" \":test\" \":extra-deps\" \"foo/bar\"] (\":k\"->keyword, \"sym\"->symbol)."} [:maybe [:vector [:maybe :string]]]]
    [:new-body {:optional true, :description "Replacement form/value source (write-form new form; edn-edit assoc-in value as edn source)"} [:maybe :string]]
    [:preview? {:optional true, :description "Dry-run mode"} [:maybe :boolean]]
    [:start-line {:optional true, :description "1-based start line — restrict read-file enrichment to a line region (strings coerced)"} [:maybe [:or :int :string]]]
    [:end-line {:optional true, :description "1-based end line — restrict read-file enrichment to a line region (strings coerced)"} [:maybe [:or :int :string]]]
    [:scope {:optional true, :description "Project scope: a project-id OR an absolute path. REQUIRED for scan/auto/sync (they refuse to silently scan the server cwd). Optional for queries (defaults to cwd-derived). Use 'scopes' for multi-project scan."} [:maybe :string]]]

   :carto/carto-transform-args
   [:map {:closed false} [:file {:description "Absolute file path for single-file mode"} [:maybe :string]] [:transform {:description "[carto_transform] The rewrite-clj micro-refactor to apply at :line/:col. Vendored from clojure-lsp (MIT)."} [:maybe [:enum "thread-first" "thread-last" "thread-first-all" "thread-last-all" "unwind-thread" "unwind-all" "cycle-if" "drag-forward" "drag-backward" "cycle-coll"]]] [:line {:description "[carto_transform] 1-indexed cursor row — point at the form to transform."} [:maybe [:or :int :string]]] [:col {:description "[carto_transform] 1-indexed cursor column."} [:maybe [:or :int :string]]] [:preview? {:optional true, :description "Dry-run mode"} [:maybe :boolean]] [:target-line {:optional true, :description "1-based line of inner sexp to patch (write-form inline-patch mode; requires target-col)"} [:maybe [:or :int :string]]] [:target-col {:optional true, :description "1-based col of inner sexp to patch (write-form inline-patch mode; requires target-line)"} [:maybe [:or :int :string]]]]

   :carto/raw-splice-args
   [:map {:closed false}
    [:file {:optional true :description "Absolute malformed Clojure source path; with no range, raw-splice returns only its structured parse diagnostic."} [:maybe :string]]
    [:files {:optional true :description "[raw-splice] The alternative to file: a vector of paths (absolute, or relative to scope's root) or ONE glob (\"src/**/*.clj\", relative to scope's root or absolute). The same range + new-text applies to EVERY file as ONE transaction: one ActionCommit (one action_undo restores all), one index pass. Every file is planned first; one that fails (range out of bounds, verdict) refuses the whole call, naming each failing file, nothing written. Preview by default; answers per-file rows and a :summary. file and files together is refused."} [:maybe [:or [:vector :string] :string]]]
    [:scope {:optional true :description "Project scope used for ActionCommit projection and immediate reindex."} [:maybe :string]]
    [:line-range {:optional true :description "End-exclusive 1-based range: {:start {:line n :col n} :end {:line n :col n}}."}
     [:maybe [:map {:closed false}
              [:start [:map {:closed false} [:line [:or :int :string]] [:col [:or :int :string]]]]
              [:end [:map {:closed false} [:line [:or :int :string]] [:col [:or :int :string]]]]]]]
    [:byte-range {:optional true :description "End-exclusive zero-based UTF-8 byte range: {:start n :end n}."}
     [:maybe [:map {:closed false} [:start [:or :int :string]] [:end [:or :int :string]]]]]
    [:start-line {:optional true :description "Flat alias for line-range start line (1-based)."} [:maybe [:or :int :string]]]
    [:start-col {:optional true :description "Flat alias for line-range start column (1-based)."} [:maybe [:or :int :string]]]
    [:end-line {:optional true :description "Flat alias for line-range end line (1-based, end-exclusive)."} [:maybe [:or :int :string]]]
    [:end-col {:optional true :description "Flat alias for line-range end column (1-based, end-exclusive)."} [:maybe [:or :int :string]]]
    [:start-byte {:optional true :description "Flat alias for UTF-8 byte-range start (zero-based)."} [:maybe [:or :int :string]]]
    [:end-byte {:optional true :description "Flat alias for UTF-8 byte-range end (zero-based, end-exclusive)."} [:maybe [:or :int :string]]]
    [:new-text {:optional true :description "Literal replacement text; empty string deletes the selected range."} [:maybe :string]]
    [:apply? {:optional true :description "Explicit true applies; omitted or false returns a no-write preview."} [:maybe :boolean]]
    [:preview? {:optional true :description "Dry-run mode"} [:maybe :boolean]]
    [:planned-hash {:optional true :description "[raw-splice] SHA-256 of the source the range was planned against; a file that no longer hashes to it is refused (:source-drifted), nothing written."} [:maybe :string]]]

   :carto/find-replace-args
   [:map {:closed false}
    [:file {:optional true :description "[find-replace] Source file, any language: absolute, or relative to scope's root. Give file or files, not both."} [:maybe :string]]
    [:files {:optional true :description "[find-replace] The alternative to file: a vector of paths (absolute, or relative to scope's root) or ONE glob (\"src/**/*.clj\"). The same find/replace/expect applies to EVERY file as ONE transaction: one ActionCommit (one action_undo restores all), one index pass. Every file is planned first; a file whose match count is not expect refuses the whole call, naming each failing file, nothing written. Preview by default; answers per-file rows and a :summary. file and files together is refused."} [:maybe [:or [:vector :string] :string]]]
    [:scope {:optional true :description "Project scope: resolves a relative file and receives the ActionCommit and reindex."} [:maybe :string]]
    [:find {:description "[find-replace] Exact text to find, matched literally (no regex). Non-empty."} :string]
    [:replace {:description "[find-replace] Literal replacement text; empty deletes each match."} :string]
    [:expect {:optional true :description "[find-replace] Number of non-overlapping matches required (default 1). Any other count is refused, naming the count and lines."} [:maybe [:or :int :string]]]
    [:apply? {:optional true :description "Explicit true applies; omitted or false returns a no-write preview."} [:maybe :boolean]]
    [:preview? {:optional true :description "Dry-run mode"} [:maybe :boolean]]]

   :carto/coll-insert-args
   [:map {:closed false}
    [:qn {:optional true :description "[coll-insert] Qualified name ns/name of the top-level form holding the literal."} [:maybe :string]]
    [:file {:optional true :description "[coll-insert] Absolute file of the form; required with :name, optional with :qn."} [:maybe :string]]
    [:name {:optional true :description "[coll-insert] Unqualified name of the top-level form, with :file."} [:maybe :string]]
    [:coll-path {:optional true :description "[coll-insert] Path from the form's value to the literal: map keys as source text (\":aliases\") or integer indices. Empty = the value itself."} [:maybe [:vector [:or :string :int]]]]
    [:element {:description "[coll-insert] Source text added: one form, or a key and a value for a map."} :string]
    [:index {:optional true :description "[coll-insert] 0-based position to insert before (map: entry index); omitted appends."} [:maybe [:or :int :string]]]
    [:scope {:optional true :description "Project scope for qn resolution, the ActionCommit and the reindex."} [:maybe :string]]
    [:apply? {:optional true :description "Explicit true applies; omitted or false returns a no-write preview."} [:maybe :boolean]]
    [:preview? {:optional true :description "Dry-run mode"} [:maybe :boolean]]]

   ;; ---- family: candidate ----
   :carto/contract-density-args
   [:map {:closed false}
    [:scope {:optional true :description "Project scope: a project-id OR an absolute path. REQUIRED for scan/auto/sync (they refuse to silently scan the server cwd). Optional for queries (defaults to cwd-derived). Use 'scopes' for multi-project scan."} [:maybe :string]]
    [:paths {:optional true :description "File/directory paths"} [:maybe [:vector [:maybe :string]]]]
    [:include-extra-paths? {:optional true :description "[contract-density] Include alias :extra-paths and wider Carto index roots (test/dev/etc.). Default false: scope scans use deps.edn :paths only. Explicit paths always win."} [:maybe [:or :boolean :string]]]
    [:limit {:optional true :description "Max results (default 50; datalog/q default 1000)"} [:maybe [:or :int :string]]]
    [:with-callers? {:optional true :description "[contract-density] Rank the abstention queue with KG caller counts (default true). false skips the per-qn caller lookups - the cheap scan for huge scopes; blocking scores then read as unobserved (nil), never zero."} [:maybe :boolean]]]

   ;; ---- family: worktree (port hive-carto.worktree.port/IWorktreePort) ----
   :carto/worktree-enter-args
   [:map {:closed false}
    [:workspace {:optional true :description "[worktree] Multi-repo workspace root the repo is named under; need not be a git repository. :directory is accepted as an alias."} [:maybe :string]]
    [:repo {:description "[worktree] Repository: a name under workspace, or an absolute path."} :string]
    [:branch {:description "[worktree] Branch the worktree checks out (created from base when absent)."} :string]
    [:base {:optional true :description "[worktree-enter] Ref a NEW branch starts from (default: the repo HEAD)."} [:maybe :string]]
    [:worktrees-root {:optional true :description "[worktree-enter] Directory worktrees are created under. Default: hive.carto.worktrees-root property, CARTO_WORKTREES_ROOT, else <dir above the main checkout>/.worktrees (from the git common dir)."} [:maybe :string]]
    [:sync? {:optional true :description "[worktree-enter] Index the worktree as a delta of its parent's index (default true)."} [:maybe :boolean]]]

   :carto/worktree-list-args
   [:map {:closed false}
    [:workspace {:optional true :description "[worktree] Multi-repo workspace root the repo is named under; need not be a git repository. :directory is accepted as an alias."} [:maybe :string]]
    [:repo {:optional true :description "[worktree] Repository: a name under workspace, or an absolute path."} :string]]

   :carto/worktree-leave-args
   [:map {:closed false}
    [:workspace {:optional true :description "[worktree] Multi-repo workspace root the repo is named under; need not be a git repository. :directory is accepted as an alias."} [:maybe :string]]
    [:repo {:description "[worktree] Repository: a name under workspace, or an absolute path."} :string]
    [:branch {:description "[worktree] Branch the worktree checks out (created from base when absent)."} :string]
    [:delete-branch? {:optional true :description "[worktree-leave] Also delete the branch (only when merged, unless discard?)."} [:maybe :boolean]]
    [:discard? {:optional true :description "[worktree-leave] Remove even with uncommitted changes, and force-delete the branch."} [:maybe :boolean]]
    [:purge? {:optional true :description "[worktree-leave] Drop the worktree scope's carto rows (default true)."} [:maybe :boolean]]]

   :carto/delete-comment-args
   [:map {:closed false}
    [:file {:optional true} [:maybe :string]]
    [:start-line {:optional true} [:maybe [:or :int :string]]]
    [:end-line {:optional true} [:maybe [:or :int :string]]]
    [:expected-text {:optional true :description "[delete-comment] Exact text of the line range to delete (lines joined by a newline; a trailing newline is ignored). The delete is refused unless the file still holds exactly this. An orphaned-comments finding's :text."} [:maybe :string]]
    [:expected-hash {:optional true :description "[delete-comment] SHA-256 hex of the line range's text (sha256: prefix allowed), an alternative or addition to expected-text. An orphaned-comments finding's :expected-hash."} [:maybe :string]]
    [:apply? {:optional true} [:maybe :boolean]]
    [:scope {:optional true} [:maybe :string]]]

   :carto/mallify-args
   [:map {:closed false}
    [:scope {:optional true :description "Project scope: a project-id OR an absolute path. REQUIRED for scan/auto/sync (they refuse to silently scan the server cwd). Optional for queries (defaults to cwd-derived). Use 'scopes' for multi-project scan."} [:maybe :string]]
    [:paths {:optional true :description "File/directory paths"} [:maybe [:vector [:maybe :string]]]]
    [:qns {:optional true :description "Qualified names for cut_edges/move_forms"} [:maybe [:vector [:maybe :string]]]]
    [:top {:optional true :description "[mallify] How many of the abstention queue's strongest blockers to drive (default 5). Ignored when qns names the targets."} [:maybe [:or :int :string]]]
    [:strategy {:optional true :description "[mallify] Registered workload strategy that exercises the targets so their calls can be observed (default \"none\" - invokes nothing, so every target abstains and only selection + purity gating are reported). The response lists the registered strategies."} [:maybe :string]]
    [:apply? {:optional true :description "Request transactional apply; certificate gates remain authoritative."} [:maybe :boolean]]
    [:reload? {:optional true :description "[mallify] load-file the touched files after an apply so the running image carries the installed contracts (default true)."} [:maybe :boolean]]
    [:with-callers? {:optional true :description "[contract-density] Rank the abstention queue with KG caller counts (default true). false skips the per-qn caller lookups - the cheap scan for huge scopes; blocking scores then read as unobserved (nil), never zero."} [:maybe :boolean]]]})

(def shared-param-docs
  "Canonical :description published for each param that more than one carto
   op-schema declares, keyed by param keyword. Each text is true for EVERY
   command that takes the param; where commands read the param differently the
   text says so per command.

   `input-properties*` publishes it verbatim in the merged tool inputSchema, so
   the merged doc depends on neither registration order nor the length of any
   one command's text. Per-op schemas keep their own :description — that is what
   `describe :of <command>` publishes, unmerged and exact for that command."
  {:apply?
   "Explicit true performs the mutation; omitted or false returns a no-write preview. On the certificate-carrying ops (formula, mallify, recipe) the gates stay authoritative — an apply whose achieved tier falls short of required-tier is REFUSED, never silently downgraded."

   :ns
   "Namespace name: the namespace to require (ensure-require), to analyze for extraction candidates (suggest-extraction), or whose source file to mutate, resolved under :scope as an alternative to :file (mutants)."

   :end-line
   "1-based end line of the target region (strings coerced). read-file / edn-edit bound the enriched read to that region; on raw-splice it is the flat alias for the line-range END coordinate, which is end-EXCLUSIVE."

   :file
   "Absolute path to the file the command operates on: the single-file mode of the search and scan ops, the source file for the editing ops, the .edn config for edn-edit, the file to delete for delete-file, and the alias for :path on create-file. read-form / write-form / delete-form require it whenever the address is a structural @path~fingerprint; raw-splice takes a possibly MALFORMED source path and, with no range, returns only its structured parse diagnostic."

   :files
   "[raw-splice / find-replace] The alternative to file: a vector of paths (absolute, or relative to scope's root) or ONE glob (\"src/**/*.clj\"). The same edit applies to EVERY file as ONE transaction: one ActionCommit (one action_undo restores all), sorted file locks, one index pass. Every file is planned first; any file that fails its precondition (find-replace's expect count, a raw-splice range out of bounds, its tier's verdict) refuses the whole call, naming each failing file, nothing written. Preview by default; answers per-file rows plus a :summary with the count of files changed. file and files together is refused."

   :function
   "DEPRECATED alias for qn. Accepted everywhere qn is, but prefer qn in new code."

   :limit
   "Max results (default 50; datalog/q default 1000; refactor-queue default 5, cap 10). structural-grep reads it as a HARD CAP: hits past it are dropped and :truncated? is set with the true :total, so an uncapped grep over a whole scope cannot blow the tool-result token budget."

   :mode
   "Per-command mode; the accepted vocabulary differs by command, so the merged tool schema publishes no enum. read-form: auto|full|minimal (enrichment). read-file: auto|full|minimal|raw, where raw returns the literal file text — exact bytes incl. standalone comments/whitespace, no KG enrichment, honouring start-line/end-line. extract-helper: preview|apply|commit, which wins over preview?. formula: greenfield|brownfield planning mode. scan-polyglot: fast|moderate|full engine index depth. `describe :of <command>` publishes the exact enum."

   :min-confidence
   "Confidence threshold (0.0-1.0). recipe / carto_detect: skip matches below it (default 0.0). rename-symbol on a foreign language tier: rename the sites graded at or above it (default 0.9) and answer the others under :left-alone; without it a write is refused while such a site may be a use."

   :name-pattern
   "Name filter; the reading differs per command. carto_search / carto_multi_search: EXACT whole-name equality (\"rerank\" matches only a form NAMED rerank), with \"/re/\" for a regex re-find and * for a glob. structural-grep: LITERAL equality unless its own match-mode says glob or regex — a bare \"*foo*\" with no match-mode matches nothing there."
   :position
   "For write-form, after/before inserts next to the qn anchor; replace (default) replaces that form. For insert-form, before/after chooses the side of the anchor; replace is refused. Other values are refused."


   :new-body
   "Replacement source text: the whole new form for write-form, the new top-level form for insert-form, and the EDN source of the value for an edn-edit assoc-in."

   :ops
   "The ops to run. multi: a vector of op-specs, each a map {:command \"read-form\" :qn \"a/b\"}, a vector [\"read-form\" {:qn \"a/b\"}], or a bare command string. multi ALSO accepts the whole batch as source text read as EDN or JSON, which this shared shape does not advertise because refactor-tx rejects a string. refactor-tx: a vector of op-spec maps, each {:op kw, ...}, order-significant and atomic, so any failure rolls back every touched file. Exact shape in `describe :of multi` / `describe :of refactor-tx`."

   :source
   "Which source the answer is read from. The vocabulary is PER COMMAND: types takes \"both\" (default), \"index\" or \"source\"; carto_refs takes \"kg\" (default for a symbol), \"live\" or \"both\". Only \"both\" is legal for both commands, and it names a different thing in each. No enum is published because either command's words are rejected by the other at its own boundary. Exact vocabulary in `describe :of <command>`."
   :head
   "PER COMMAND: schema reads it as the contract dialect, \"=>\" (malli) or \"fdef\" (clojure.spec); impact-tests reads it as the git revision closing a :base range (default HEAD). No enum is published because a revision is never a dialect."

   :strategy
   "The named strategy to run under. multi: how the batch executes, \"sequential\" (default, order preserved) or \"parallel\"; an unregistered name is REFUSED loudly and the batch still runs sequentially, never a silent downgrade. mallify: the registered workload strategy that exercises the targets so their calls can be observed, default \"none\", and the response lists what is registered."

   :ns-pattern
   "Namespace pattern; the reading differs per command. carto_search / carto_multi_search: PREFIX — a namespace must START with it (\"hive-mcp.memory\" hits, plain \"memory\" does not); add * for a glob, so \"*memory*\" is the contains form. semantic-grep: plain SUBSTRING filter. For both commands, prefix `=` (e.g. `=hive-mcp.memory`) to opt into exact literal namespace equality. structural-grep: EXACT literal namespace unless its match-mode is glob or regex, and a bare literal ns is resolved through the carto index to that namespace's file(s) only."

   :paths
   "File/directory paths. Every command that takes :paths NARROWS its work to them, EXCEPT scan-polyglot, which REFUSES the param: the polyglot analyzer's unit of work is a whole project directory, so a path list cannot narrow that scan. carto_callers / carto_callees / impact / carto_refs read them as a ROW filter, each path resolved relative to the scope root (absolute paths kept): paths=[\"src\"] answers only the call sites whose file lies under src/, the :summary says so and counts the rows it left out. Their default answer already splits counts by top directory (:counts {:call-sites :caller-fns :by-root {\"src\" .. \"test\" ..}}), so the src count is read directly."

   :pattern
   "Clojure source text of a structural pattern, ?vars marking the holes — the match pattern for structural-search and carto_multi_search's structural mode, and the left-hand side of a rewrite, whose :to template reuses the same ?vars."

   :preview?
   "Dry-run: return the plan or diff and touch nothing. The editing ops default it to false — pass true to preview; formula defaults it to TRUE and needs apply? true to mutate. extract-helper's mode (preview|apply|commit) wins over preview? when both are given."

   :qn
   "Qualified name ns/fn-name — the canonical form address across carto commands (read-form, write-form, delete-form, rename-symbol, carto_definition, carto_callers, carto_callees, carto_implements, carto_refs, fn, impact, action_plan). read-form / write-form / delete-form additionally accept an @path~fingerprint structural address in this field, which requires :file."

   :query
   "Query source. semantic-grep / carto_multi_search: a natural-language string, embedding-ranked. datalog / q: the Datalog query as EDN SOURCE TEXT passed as a JSON string (alias for :datalog), e.g. \"[:find ?qn :where [?e :form/qn ?qn]]\"."

   :repair-aliases?
   "With verify-load? on: when a reload is refused because an alias of the reloaded namespace still points at another namespace, remove that one stale alias (ns-unalias) and retry the load once. Only an alias of the namespace the file itself declares is touched, no namespace is ever removed, a failed retry puts the alias back, and :alias-repair in the load result reports what was done. Default off: the failure then carries :alias-conflict with the exact repair form."

   :required-tier
   "Minimum certificate tier the refactor must discharge before it may be APPLIED. When the achieved tier falls short the apply is REFUSED, never silently downgraded; every response carries :certificate. structural|malli|typed|generative|proof are accepted by both recipe and formula and are the published enum; recipe additionally accepts \"none\" (its default), which formula rejects on purpose — none is not caller-selectable there."

   :rollback-on-load-fail?
   "When verify-load? is on and a reloaded file fails to compile, restore the snapshot — roll the whole transaction back and return :load-verify-failed. Default off."

   :scope
   "Project scope: a project-id OR an absolute path. REQUIRED for scan/auto/sync (they refuse to silently scan the server cwd). Optional elsewhere, defaulting to the cwd-derived scope; it selects the index the command reads, the graph a transaction is verified against, and the scope an ActionCommit is projected into. Use 'scopes' for a multi-project scan."

   :scopes
   "Multi-project scan: seq of project-ids / absolute paths — e.g. [\"hive-knowledge\" \"hive-agent\" \"hive-dsl\" \"hive-events\" \"hive-test\"]. Scopes run serially with per-scope error isolation; status is pollable per-scope."

   :start-line
   "1-based start line of the target region (strings coerced). read-file / edn-edit bound the enriched read to that region; on raw-splice it is the flat alias for the line-range START coordinate."

   :target-col
   "1-based column of the inner sexp to patch; requires target-line. write-form's inline-patch mode, and carto_transform's alias for its cursor column :col."

   :target-file
   "Destination source file: the file a new namespace is written to (extract-namespace / move-namespace / action_plan) or the file that receives the shared helper (extract-helper)."

   :target-line
   "1-based line coordinate, an integer everywhere — delete-form rejects the string spelling the other two coerce. write-form without qn: with file, the line the WHOLE top-level form to replace starts on, which is how a nameless form such as (m/=> f schema) is addressed; with target-col too, the line of the inner sexp to patch. carto_transform: the line of the inner sexp, requires target-col. delete-form: the top-level form's line, for legacy qn disambiguation or a nameless form."

   :target-ns
   "Destination namespace: the new namespace for extract-namespace / move-namespace / move_forms, the namespace that will hold the extracted helper for extract-helper, and the namespace callers are re-pointed at for update_callers_requires."

   :verify-load?
   "After a successful edit, reload each changed file in the live JVM to confirm it compiles; attaches :load-verify {:load-ok? :load-results [{:file :status :error :cause}]}. Surfaces CompilerExceptions the nREPL bridge swallows. Default off."})

(def divergent-param-waivers
  "Params whose per-op :description MUST stay divergent, mapped to the reason.
   A waived param is exempt from the collision report `input-properties*`
   returns under :conflicts: its commands read the same param NAME with
   different semantics, so unifying their per-op text would make one command's
   published contract false. The merged tool doc carries the cross-command
   summary from `shared-param-docs` instead; `describe :of <command>` keeps
   publishing the exact per-op text.

   Contract: an entry here asserts that no single sentence is true for every
   command that takes the param. Removing an entry asserts the opposite — that
   every command now reads the param the same way — which is a claim about the
   handlers, not about the docstrings."
  {:paths
   "Every other command that takes :paths NARROWS its work to those files; scan-polyglot REFUSES it, because the polyglot analyzer's unit of work is a whole project directory and a path list cannot narrow it. Publishing 'File/directory paths' there would advertise a capability the command rejects."

   :ns-pattern
   "carto_search / carto_multi_search match it as a PREFIX, semantic-grep as a SUBSTRING, structural-grep as an EXACT literal namespace whose wildcards come only from its own match-mode."

   :name-pattern
   "carto_search / carto_multi_search match it as EXACT whole-name equality with /re/ and * escapes; structural-grep matches LITERALLY unless its own match-mode says glob or regex."})

(def shared-param-fragments
  "Published JSON-Schema fragment for each shared param whose owning schemas
   CONSTRAIN THE VALUE differently, keyed by param keyword. `input-properties*`
   publishes the fragment as written, then attaches the `shared-param-docs`
   text — so every key here must also carry a `shared-param-docs` entry.

   Contract: the fragment admits no value that an owning command's malli gate
   rejects. A narrowing key (an :enum, a type branch) survives only when EVERY
   owning schema accepts it; where the owners' vocabularies do not intersect the
   key is dropped and the per-command vocabulary lives in the canonical
   description, exact in `describe :of <command>`. Merging whole derived
   fragments instead publishes one command's constraint over all of them."
  {;; read-form auto|full|minimal, read-file +raw, extract-helper
   ;; preview|apply|commit, formula greenfield|brownfield — empty intersection.
   :mode          {:oneOf [{:type "string"} {:type "null"}]}

   ;; structural-search requires :pattern; the other two accept nil.
   :pattern       {:type "string"}

   ;; semantic-grep requires :query; datalog/q's EDN annotation is false for
   ;; the natural-language readings.
   :query         {:type "string"}

   ;; recipe also accepts "none"; formula's gate rejects it.
   :required-tier {:oneOf [{:type "string"
                            :enum ["structural" "malli" "typed"
                                   "generative" "proof"]}
                           {:type "null"}]}

   ;; write-form / carto_transform coerce the string spelling; delete-form's
   ;; gate takes :int only.
   :target-line   {:oneOf [{:type "integer"} {:type "null"}]}

   ;; multi also accepts SOURCE TEXT (a string read as EDN or JSON);
   ;; refactor-tx's gate takes a vector of op-maps only. The string branch is
   ;; dropped because refactor-tx rejects it, and multi's extra spelling is
   ;; documented rather than advertised.
   :ops           {:oneOf [{:type "array"} {:type "null"}]}

   ;; types reads "both" | "index" | "source"; carto_refs reads
   ;; "live" | "kg" | "both". The vocabularies meet only at "both", so the
   ;; enum is dropped. Publishing the intersection would refuse every other
   ;; value for BOTH commands, and publishing either command's enum told the
   ;; caller that the other command's words were legal. carto_refs rejecting
   ;; an advertised "index" at its own boundary is what surfaced this.
   :source        {:oneOf [{:type "string"} {:type "null"}]}

   ;; multi accepts a keyword as well as a string; mallify takes a string.
   ;; A keyword has no JSON spelling, so string is the whole publishable
   ;; intersection and no branch is lost.
   :strategy      {:oneOf [{:type "string"} {:type "null"}]}

   ;; schema reads "=>" | "fdef"; impact-tests reads a git revision. The
   ;; enum would refuse every revision, so only the string type survives.
   :head          {:oneOf [{:type "string"} {:type "null"}]}})

(def ^:private shared-command-schemas
  "Commands whose public name deliberately shares a baseline schema or differs
   from the mechanical separator-normalized-command-args convention."
  {"carto_definition"   :carto/read-form-args
   "carto_callers"      :carto/edge-args
   "carto_callees"      :carto/edge-args
   "carto_implements"   :carto/qn-args
   "carto_implementers" :carto/qn-args
   "carto_search"       :carto/search-args
   "carto_multi_search" :carto/multi-search-args})

(defn command-schema-key
  "Return the registered schema key advertising command's params, or nil when
   that command has no per-command schema. Separator-normalized command names
   map mechanically to :carto/<command>-args; the few shared schemas are
   declared in shared-command-schemas."
  [command]
  (let [command (some-> command name)
        candidate (or (get shared-command-schemas command)
                      (when command
                        (keyword "carto"
                                 (str (str/replace command "_" "-") "-args"))))]
    (when (contains? schemas candidate)
      candidate)))

(declare install!)

(defn command-input-properties
  "Derived MCP input properties advertised for one command, keyed by keyword.
   Returns nil when the command has no per-command schema. This is the
   per-command half of input-properties, used by the schema/handler audit."
  [command]
  (install!)
  (when-let [schema-key (command-schema-key command)]
    (:properties (der/input-schema schema-key))))

(defn install!
  "Register all carto op-schemas into the hive-spi registry. Idempotent.
   Returns the vec of registered keys."
  []
  (reg/register-all! schemas))

(defn uninstall!
  "Remove carto op-schemas from the hive-spi registry. Returns removed keys."
  []
  (reg/deregister-all! (keys schemas)))

(defn- prop-description
  "Non-blank :description carried by a derived JSON-Schema property — read from
   the property itself, else from the first :allOf/:anyOf/:oneOf branch that
   carries one. Returns the string, or nil when the property carries none."
  [prop]
  (when (map? prop)
    (or (let [d (:description prop)]
          (when-not (str/blank? d) d))
        (some prop-description
              (concat (:allOf prop) (:anyOf prop) (:oneOf prop))))))

(defn- better-candidate?
  "True when candidate `b` displaces `a` as a param's advertised property:
   a described candidate beats an undescribed one, and between two described
   candidates the longer :description wins. Equal-length or equal descriptions
   keep `a`. Both candidates are {:prop json :schema schema-key :desc str-or-nil}."
  [a b]
  (let [da (:desc a)
        db (:desc b)]
    (boolean
     (and db (or (nil? da) (> (count db) (count da)))))))

(defn- published-property
  "JSON-Schema fragment published for `param` in the merged tool doc: the
   authored `shared-param-fragments` entry when the owning schemas constrain the
   value differently, else `derived`; carrying the `shared-param-docs` text when
   one is declared. A param no canonical entry names keeps `derived` unchanged."
  [param derived]
  (cond-> (get shared-param-fragments param derived)
    (contains? shared-param-docs param)
    (assoc :description (get shared-param-docs param))))

(defn- absorb-schema-props
  "Fold `schema-key`'s derived MCP :properties into the per-param accumulator
   {param-kw {:prop json :schema schema-key :desc str-or-nil
              :described [{:schema schema-key :desc str} ...]}}.
   Each param is resolved independently via `better-candidate?`; :described
   collects every candidate that carried a description, winner included."
  [acc schema-key]
  (reduce (fn [acc [param prop]]
            (let [cand    {:prop prop :schema schema-key :desc (prop-description prop)}
                  current (get acc param)
                  winner  (if (or (nil? current) (better-candidate? current cand))
                            cand
                            current)
                  seen    (cond-> (:described current [])
                            (:desc cand) (conj {:schema schema-key :desc (:desc cand)}))]
              (assoc acc param (assoc winner :described seen))))
          acc
          (:properties (der/input-schema schema-key))))

(defn- alias-siblings
  "Candidate canonical spellings of a snake_case alias param, most specific
   first: `:as_of` -> `:as-of`; `:preview_` -> `:preview?` (a trailing `_`
   stands for `?`); `:allow_failures` -> `:allow-failures?` as well."
  [param]
  (let [n (name param)]
    (when (str/includes? n "_")
      (let [kebab (str/replace n "_" "-")]
        (distinct
         (cond-> []
           (str/ends-with? n "_")
           (conj (keyword (str (subs kebab 0 (dec (count kebab))) "?")))
           true (conj (keyword kebab) (keyword (str kebab "?")))))))))

(defn inherit-alias-descriptions
  "Pure. Give every undescribed snake_case alias in `published` (param ->
   JSON-Schema property) the description of its described kebab-case sibling,
   prefixed \"snake_case alias for :<sibling>. \". The text is derived, never
   copied into a doc table, so it cannot drift from the canonical entry. A
   described alias, and an alias without a described sibling, are unchanged."
  [published]
  (reduce-kv
   (fn [m param prop]
     (if (prop-description prop)
       m
       (if-let [[sib desc] (some (fn [s]
                                   (when-let [d (prop-description (get published s))]
                                     [s d]))
                                 (alias-siblings param))]
         (assoc m param (assoc (if (map? prop) prop {})
                               :description
                               (str "snake_case alias for :" (name sib) ". " desc)))
         m)))
   published
   published))

(defn- compute-input-properties
  "The uncached derivation behind `input-properties*`. Assumes registration
   already happened. Never throws."
  []
  (let [merged   (reduce absorb-schema-props {} (sort (keys schemas)))
        published (inherit-alias-descriptions
                   (reduce-kv (fn [m param v]
                                (assoc m param (published-property param (:prop v))))
                              {}
                              merged))
        collided (->> merged
                      (keep (fn [[param {:keys [schema desc described]}]]
                              (let [losers (into []
                                                 (comp (remove #(= (:desc %) desc))
                                                       (map :schema))
                                                 described)]
                                (when (seq losers)
                                  {:param  param
                                   :winner schema
                                   :losers (vec (sort losers))}))))
                      (sort-by :param))
        bucket   (group-by (fn [{:keys [param]}]
                             (cond
                               (contains? divergent-param-waivers param) :waived
                               (contains? shared-param-docs param)       :canonicalized
                               :else                                     :conflicts))
                           collided)
        conflicts (vec (:conflicts bucket))
        undescribed (->> published
                         (keep (fn [[param prop]]
                                 (when-not (prop-description prop) param)))
                         sort
                         vec)]
    (when (seq conflicts)
      (log/warn "carto op-schemas: unwaived competing :description for"
                (count conflicts) "param(s):" (mapv :param conflicts)))
    {:properties    published
     :conflicts     conflicts
     :canonicalized (mapv :param (:canonicalized bucket))
     :waived        (mapv :param (:waived bucket))
     :undescribed   undescribed}))

(def ^:private input-properties-cache
  "The last `compute-input-properties` answer, keyed by the IDENTITY of the
   registry map it was derived from: `{:registered map :value result}`.

   Every carto call reads this (param coercion derives its target set from
   it), and the derivation walks every registered schema. The registry is an
   atom over a persistent map, so any registration that changes a schema
   yields a new map and misses the cache, while `install!` re-registering the
   same forms leaves the identical map in place and hits it.

   A plain def, not defonce: reloading this namespace changes `schemas`, and
   the cache must not outlive the forms it was computed from."
  (atom nil))

(defn input-properties*
  "Deterministic per-param union of the derived MCP inputSchema :properties
   across all registered carto op-schemas, plus the merge report. Ensures
   registration first (install!).

   Walks (sort (keys schemas)) and resolves each param independently. A param
   `shared-param-docs` / `shared-param-fragments` names is published from that
   canonical entry; any other param falls back to the derived candidates, one
   carrying a non-blank :description beats one that carries none, the longer
   :description wins between two described candidates, and the lower sorted
   schema key breaks any remaining tie.

   -> {:properties    {param-kw json-prop}   ; keyword keys, never strings
       :conflicts     [{:param param-kw :winner schema-key :losers [schema-key ...]}]
       :canonicalized [param-kw ...]         ; collision settled by shared-param-docs
       :waived        [param-kw ...]         ; divergence declared intentional
       :undescribed   [param-kw ...]}        ; sorted; nothing documents these

   A param whose schemas supply non-equal descriptions lands in exactly one of
   :waived (named by `divergent-param-waivers`), :canonicalized (named by
   `shared-param-docs`), or :conflicts. :conflicts is therefore the UNRESOLVED
   remainder: it is logged at WARN when derived and ratcheted by the capability
   suite.

   Memoized on the registry map's identity (see `input-properties-cache`), so
   the per-call cost is one registration check. Never throws."
  []
  (install!)
  (let [registered (reg/registered)
        cached     @input-properties-cache]
    (if (and cached (identical? registered (:registered cached)))
      (:value cached)
      (let [value (compute-input-properties)]
        (reset! input-properties-cache {:registered registered :value value})
        value))))

(defn input-properties
  "Union of MCP inputSchema :properties across all registered carto op-schemas
   — the single-sourced tool-doc param set, derived from the same malli schemas
   that validate at the op boundary. Ensures registration first (install!).
   Keys are keyword param names (never strings) — the tool-def consumer keys on
   keywords. The :properties half of `input-properties*`; a param more than one
   schema declares is published from `shared-param-docs` /
   `shared-param-fragments` when either names it, otherwise from the
   deterministic derived merge."
  []
  (:properties (input-properties*)))

;; Contribute schemas at ns load (idempotent). Addon initialize! also calls
;; install! for lifecycle-owned registration; shutdown! calls uninstall!.
(install!)
