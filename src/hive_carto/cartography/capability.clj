(ns hive-carto.cartography.capability
  "carto's capability declarations: the machine-readable description of which
   carto commands exist, what they accept, and how stable they are.

   Contract: DATA only. Nothing here references a handler fn and nothing
   dereferences a schema — :schema values are hive-spi registry keys, resolved
   by the projection layer. `manifest` takes the dispatcher's handler keys as
   an argument and returns a map conforming to
   hive-addon.capability/CapabilityManifest."
  (:require [hive-addon.capability :as cap]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

;; =============================================================================
;; Command declarations
;; =============================================================================

(def ^:private specs
  "Vector of hive-addon.capability/CommandSpec, one entry per DECLARED carto
   command. Every :command must be a member of the manifest's :all-commands;
   a dispatchable command absent from this vector is :capability/undeclared."
  [{:command   "multi"
    :summary   "Run N carto commands in one call, with shared param defaults, per-op error isolation and one decoded JSON document back."
    :schema    :carto/multi-args
    :stability :stability/stable
    :effects   #{:effect/read :effect/write}
    :group     "composition"
    :examples  [{:args {:scope "hive-carto"
                        :ops   [{:command "carto_search" :ns-pattern "hive-carto.cartography.handlers.multi" :limit 5}
                                "patterns-list"
                                ["carto_callers" {:qn "hive-carto.cartography.handlers.multi.step/run-one"}]]}
                 :note "Three op spellings, one shared :scope. Each op's payload is DECODED into the response, so N calls answer as ONE document instead of N JSON strings nested inside one."}
                {:args {:scope "hive-carto"
                        :ops   [{:command "carto_search" :name-pattern "run-one" :limit 1}
                                {:command "read-form" :qn "$ref:$0.results.0.qn"}]}
                 :note "A $ref names an EARLIER op by index and a dot-path into its decoded payload; $0 alone is that whole payload. An unresolvable ref fails ONLY its own op."}
                {:args {:scope "hive-carto"
                        :strategy "parallel"
                        :ops   ["patterns-list" "recipe-list" "carto-editing-status"]}
                 :note "parallel is admitted only for a read-only, ref-free batch; a batch that writes or uses refs is REFUSED loudly under :parallel-refused and runs sequentially."}]}

   {:command   "types"
    :summary   "What is TYPED in a scope, in any notation, and how far the static evidence climbs the verification ladder."
    :schema    :carto/types-args
    :stability :stability/experimental
    :effects   #{:effect/read}
    :group     "query"
    :examples  [{:args {:scope "hive-carto" :ns-pattern "hive-carto.cartography.verify"}
                 :note "Notations are an OPEN dialect registry, folded first-match. The chain that answered comes back as :dialects, and :by-dialect says which one claimed each fact — adding Elm or TypeScript is registering a dialect, not editing carto."}
                {:args {:scope "hive-carto" :ns-pattern "hive-carto.cartography.typed-anns" :source "index"}
                 :note "The index leg ALONE, on a namespace that is nothing but t/ann and t/defalias: it answers 0, because the scanner mints no entry for those forms. Re-run without :source to see the same namespace through the source leg. This is why \"both\" is the default."}
                {:args {:scope "hive-carto" :tier "proof"}
                 :note "One rung of the ladder. :ladder counts evidence for every rung and names the highest reached, using the SAME tier vocabulary CARTO-VERIFY certificates use — but its :evidence/rung is :static-index, so it reports what is WRITTEN, never what a verifier discharged."}]}

   {:command   "write-form"
    :summary   "Replace one top-level form addressed by qn, or patch an inner sexp addressed by file plus target-line and target-col."
    :schema    :carto/write-form-args
    :stability :stability/stable
    :effects   #{:effect/write}
    :group     "editing"
    :examples  [{:args {:qn       "hive-carto.cartography.op-schemas/input-properties"
                        :new-body "(defn input-properties [] (install!) (:properties (input-properties*)))"
                        :preview? true}
                 :note "Dry-run first; drop :preview? to apply."}
                {:args {:file        "/abs/path/to/src/acme/core.clj"
                        :target-line 42
                        :target-col  7
                        :new-body    "(inc x)"}
                 :note "Inline-patch mode: :target-line and :target-col are required together."}]}

   {:command   "scan"
    :summary   "Full cold structural scan of one or more project scopes into the carto index."
    :schema    :carto/scan-args
    :stability :stability/stable
    :effects   #{:effect/index :effect/read}
    :group     "indexing"
    :examples  [{:args {:scope "hive-carto"}
                 :note ":scope is a project-id or an absolute project path."}
                {:args {:scopes ["hive-spi" "hive-dsl"]}
                 :note "Scopes run serially with per-scope error isolation; status is pollable per scope."}]}

   {:command   "run-tests"
    :summary   "Hot in-process clojure.test run: one test namespace, or every *-test ns under a test dir."
    :schema    :carto/run-tests-args
    :stability :stability/experimental
    :effects   #{:effect/exec :effect/read}
    :group     "verification"
    :examples  [{:args {:namespace "hive-carto.cartography.op-schemas-test"}}
                {:args {:dir "test/hive_carto/cartography" :scope "hive-carto"}
                 :note ":dir is the TEST root; :directory is the PROJECT dir. They are NOT aliases."}]}

   {:command   "patterns-list"
    :summary   "List the saved pattern library: named house rules the codebase can answer about itself."
    :schema    :carto/patterns-list-args
    :stability :stability/experimental
    :effects   #{:effect/read}
    :group     "query"
    :examples  [{:args {}
                 :note "Each entry carries :kind — :structural runs s-expression templates over source, :detector delegates to a registered carto detector."}]}

   {:command   "patterns-run"
    :summary   "Run one saved pattern over a scope and return its offending sites."
    :schema    :carto/patterns-run-args
    :stability :stability/experimental
    :effects   #{:effect/read}
    :group     "query"
    :examples  [{:args {:pattern-key "silent-catch" :scope "hive-carto"}
                 :note "REPL parity: (q/pattern :silent-catch) answers identically."}
                {:args {:pattern-key "closed-dispatch" :scope "hive-carto" :limit 20}
                 :note ":count stays the FULL count when :limit truncates the hit list; a structural rule also reports how many hits were :excluded as pattern definitions."}]}

   {:command   "ask"
    :summary   "One question about the codebase, with carto picking the modality and reporting which one it picked."
    :schema    :carto/ask-args
    :stability :stability/experimental
    :effects   #{:effect/read}
    :group     "query"
    :examples  [{:args {:question "(swap! ?a ?f ?&args)" :scope "hive-carto"}
                 :note "An s-expression routes to structural search; ?&args matches any number of trailing forms."}
                {:args {:question "hive-carto.cartography.q/shape" :scope "hive-carto"}
                 :note "A ns/name routes to the definition plus its callers and callees."}
                {:args {:question ":silent-catch" :scope "hive-carto"}
                 :note "A saved-pattern keyword routes to the pattern library; prose routes to multi-modal search."}]}

   {:command   "understand"
    :summary   "Definition, edges, blast radius and observed runtime behaviour for one qualified name."
    :schema    :carto/understand-args
    :stability :stability/experimental
    :effects   #{:effect/read}
    :group     "query"
    :examples  [{:args {:qn "hive-carto.cartography.structural-search/explain-pattern" :scope "hive-carto"}
                 :note "Static only. Nothing is invoked, and :runtime says :observed? false with the reason."}
                {:args {:qn     "hive-carto.cartography.structural-search/explain-pattern"
                        :scope  "hive-carto"
                        :sample "[[(quote (str ?a ?b))]]"}
                 :note "With :sample the fn IS invoked once per argument vector, under a runtime-trace recorder — an effect, so it is opt-in."}]}

   ;; Declared because it WRITES: left to the :capability/undeclared fallback,
   ;; `describe` reported raw-splice as :effect/read while it rewrites files,
   ;; journals an ActionCommit and reindexes (CARTO-RAW-SPLICE-CAPABILITY).
   {:command   "raw-splice"
    :summary   "Replace a literal line- or byte-range of a source file, including one that does not parse; the repair path when structural editors refuse a malformed file."
    :schema    :carto/raw-splice-args
    :stability :stability/experimental
    :effects   #{:effect/read :effect/write :effect/index}
    :group     "editing"
    :examples  [{:args {:file "/abs/path/to/src/acme/core.clj"}
                 :note "No range: returns only the file's structured parse diagnostic. Nothing is written."}
                {:args {:file       "/abs/path/to/src/acme/core.clj"
                        :scope      "acme"
                        :start-line 12 :start-col 1
                        :end-line   13 :end-col 1
                        :new-text   "(defn f [x] (inc x))\n"}
                 :note "Preview by default: answers the changed window (differing lines plus 3 of context), never the whole file. Ranges are end-EXCLUSIVE and 1-based."}
                {:args {:file       "/abs/path/to/src/acme/core.clj"
                        :scope      "acme"
                        :start-byte 120 :end-byte 128
                        :new-text   ""
                        :preview?   false}
                 :note "Applies: `preview? false` and `apply? true` both write. The write is journaled as an ActionCommit and the file is reindexed in :scope."}
                {:args {:files      ["src/acme/a.clj" "src/acme/b.clj"]
                        :scope      "acme"
                        :start-line 1 :start-col 1 :end-line 1 :end-col 1
                        :new-text   ";; SPDX-License-Identifier: EPL-2.0\n"
                        :apply?     true}
                 :note "files instead of file (a vector, or one glob such as \"src/**/*.clj\"): the same splice on every file as ONE transaction, one ActionCommit (one action_undo restores all), one index pass. Any file that fails to plan refuses the whole call, naming each; nothing is written. file and files together is refused."}]}

   {:command   "find-replace"
    :summary   "Exact-text find and replace in one source file of any language, guarded by the match count; writes through raw-splice (journal + reindex)."
    :schema    :carto/find-replace-args
    :stability :stability/experimental
    :effects   #{:effect/read :effect/write :effect/index}
    :group     "editing"
    :examples  [{:args {:file "/abs/path/to/main.go" :find "Timeout: 5" :replace "Timeout: 30"}
                 :note "Preview: exactly one match required; zero or several is refused with the count and lines."}
                {:args {:file "src/acme/core.clj" :scope "acme" :find "old-name" :replace "new-name" :expect 3 :apply? true}
                 :note "Replaces all three; a relative file resolves against the scope root."}
                {:args {:files "src/**/*.go" :scope "acme" :find "Timeout: 5" :replace "Timeout: 30"}
                 :note "files (a vector, or one glob relative to the scope root) instead of file: the same edit on every file as ONE transaction, one ActionCommit, one index pass. Preview by default with per-file rows; any file whose count is not expect refuses the whole call, naming each."}]}

   {:command   "coll-insert"
    :summary   "Append or insert one element into a vector/set/map literal inside a named top-level form, without retyping the form."
    :schema    :carto/coll-insert-args
    :stability :stability/experimental
    :effects   #{:effect/read :effect/write :effect/index}
    :group     "editing"
    :examples  [{:args {:qn "acme.core/handlers" :element "#'acme.core/new-handler"}
                 :note "Appends to the def's value; a one-per-line literal keeps one per line."}
                {:args {:qn "acme.core/config" :coll-path [":deps"] :element ":y 2" :index 0 :apply? true}
                 :note "Inserts a map entry first in the :deps map under the def's value."}]}

   {:command   "mutants"
    :summary   "Structural mutants of one Clojure file for mutation testing: single-node rewrites from an open operator registry. Applies nothing."
    :schema    :carto/mutants-args
    :stability :stability/experimental
    :effects   #{:effect/read}
    :group     "verification"
    :examples  [{:args {:ns "hive-carto.cartography.mutants.syntax" :scope "hive-carto"
                        :operators ["flip-comparison"] :limit 5}
                 :note "Each mutant carries :mutant/id <ns>/<form>#<operator>@<line>:<col>, :mutant/original and :mutant/replacement, :mutant/form-source and :mutant/source. :by-operator counts every operator answered; :operators lists the registry."}]}])

(def ^:private index-specs
  "CommandSpecs for the two-tier indexing surface.

   Declared separately from `specs` only so the polyglot pair is reviewable as
   one unit; `manifest` reads the concatenation, so membership is identical.

   Both carry :effect/index alongside :effect/read. `scan-polyglot` writes
   entries, KG edges AND per-file hash rows across an entire scope, so
   reporting it as a read would have understated it by the whole of its
   effect — the reason it is declared here rather than left to the
   :capability/undeclared fallback."
  [{:command   "schema"
    :summary   "What is contracted in a scope, and by what — the :has-schema payload as an answer instead of hand-written datalog."
    :schema    :carto/schema-args
    :stability :stability/experimental
    :effects   #{:effect/read}
    :group     "query"
    :examples  [{:args {:qn "hive-carto.cartography.schema-query/matches?" :scope "hive-carto"}
                 :note "The contract constraining exactly that fn. A fn with no m/=> is uncontracted rather than missing — contract-density ranks that queue."}
                {:args {:ns-pattern "hive-carto.cartography.scan" :scope "hive-carto"}
                 :note "Every contract whose subject lives under that namespace prefix, split by dialect under :by-head. Reads today's index; no re-index."}]}

   {:command   "scan-polyglot"
    :summary   "Index a scope's NON-Clojure sources into the same carto index, so one search spans every language. Async: returns a scan-id to poll with `status`."
    :schema    :carto/scan-polyglot-args
    :stability :stability/experimental
    :effects   #{:effect/index :effect/read}
    :group     "indexing"
    :examples  [{:args {:scope "/abs/path/to/a/go/project"}
                 :note "Writes carto entries + KG edges tagged with the provider tier, so `carto search` and `carto callers` answer across languages afterwards. Returns once the scan is DISPATCHED, not once it has finished."}
                {:args {:scope "/abs/path/to/repo" :mode "full"}
                 :note "Deeper engine mode resolves more relations per file and costs proportionally more; \"fast\" is the default. Follow a long one with `status`, which reports engine-index / engine-nodes / engine-edges / index / kg / hashes and the time spent in the current phase."}]}

   {:command   "auto"
    :summary   "Index a scope the cheapest valid way, across BOTH tiers: Clojure routes to scan/sync/no-op, non-Clojure sources route independently on their own staleness."
    :schema    :carto/auto-args
    :stability :stability/stable
    :effects   #{:effect/index :effect/read}
    :group     "indexing"
    :examples  [{:args {:scope "hive-carto"}
                 :note "Each tier is classified separately — a changed .go file does not make the Clojure index stale, and neither leg's verdict gates the other's work."}
                {:args {:scope "/abs/path/to/repo" :polyglot "off"}
                 :note "Clojure leg only. Default \"auto\" runs the polyglot leg when that tier is cold or stale; \"force\" runs it regardless."}]}])

;; =============================================================================
;; Manifest
;; =============================================================================

(defn manifest
  "handler-keys -> the carto CapabilityManifest.

   handler-keys is the key sequence of the carto dispatcher's handler map.
   \"help\" is added on top of it: help dispatches from a cond branch, not from
   a handler-map entry, so :all-commands = (set handler-keys) + \"help\"."
  [handler-keys]
  {:tool         "carto"
   :owner        :hive-carto/addon
   :version      "0.1.0"
   :description  "Structural codebase cartography — persistent form-level map with KG edges"
   :all-commands (into #{"help"} (map name) handler-keys)
   :envelope     cap/default-envelope
   :commands     (into specs index-specs)})
