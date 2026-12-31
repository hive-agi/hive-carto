;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.lang.ports
  "The seams of the foreign-tier edit path. Protocols only: no implementation,
   no require, so an AOT compile of a consumer never drags a tier library in.

   Role-sized. A tier that can address and edit but cannot render form data
   satisfies `ILangEdit` and not `ILangRender`, and `satisfies?` is then the
   capability probe — a stated limit rather than a nil entry a caller
   discovers at its first call.")

(defprotocol ILangDialect
  "Identity: which language, and which files belong to it."
  (language [tier]
    "The language keyword, e.g. :go.")
  (claims-extension? [tier ext]
    "True when a file with extension `ext` (lowercased, no dot) is this
     tier's."))

(defprotocol ILangRender
  "Form data -> source text. The capability that makes a declaration
   GENERATED rather than typed."
  (form-data? [tier v]
    "True when `v` is a node this tier can render.")
  (render-node [tier node]
    "Node -> source text, or {:error ... :reason ...}."))

(defprotocol ILangParse
  "Source text -> form data. The inverse of `ILangRender`, and the capability
   that makes a declaration READ as something to restructure rather than as
   text to re-type.

   Separate from `ILangRender` because the two are independently attainable:
   a tier can generate a language long before it can parse one, which is
   exactly where the Go tier stood."
  (parse-source [tier source]
    "Source text -> {:decls [node ...]} naming this tier's declarations in
     source order, or {:error ... :reason ...}. A tier that names no parser
     answers the failure; a failure here is never fatal to a read, which
     falls back to text."))

(defprotocol ILangIndex
  "A whole module -> its declarations and relations, as hive-shape's
   IndexAnswer. The capability that makes a tier an ANALYZER: carto's
   polyglot scan plugs any tier satisfying this in beside the generic engine,
   and tells the engine to leave that tier's files alone.

   Separate from the other roles because it is independently attainable: a
   tier that indexes but cannot edit is still worth plugging in, and a tier
   that edits but cannot index keeps every verb it already had."
  (index-module [tier root opts]
    "IndexAnswer, or a Failure. `opts` {:probe? true} answers {:available? bool}
     and indexes nothing."))

(defprotocol ILangRefs
  "Every site of one declaration's name across a module, as hive-shape's
   RefsAnswer. What a rename is planned from: each site is an end-exclusive
   column range on one line, spliced verbatim."
  (refs-of [tier root id opts]
    "RefsAnswer, or a Failure."))

(defprotocol ILangCheck
  "The language's own MODULE-level gate after an edit lands: formatter sweep,
   vet, build, tests, each named with its verdict, as hive-shape's
   CheckAnswer. A transaction runs it before it keeps anything."
  (check-module [tier root files opts]
    "CheckAnswer, or a Failure."))

(defprotocol ILangPattern
  "A source snippet with placeholders -> the tier's form data with HOLES, as
   hive-shape's PatternAnswer. What a structural rewrite matches against a
   parsed declaration and substitutes into it; the unification itself is
   hive-shape's and language-neutral."
  (pattern-of [tier snippet opts]
    "PatternAnswer, or a Failure."))

(defprotocol ILangImports
  "A file's DEPENDENCY HEADER, edited as a whole. Pure: source text in,
   candidate source text out, like every method of `ILangEdit`.

   Separate from `ILangEdit` because an import is not a top-level declaration
   addressable by a qn, so no extent locates it. Separate from the CONSUMER
   because whether an unreferenced entry is fatal is the language's business:
   an orphaned Go import fails the build where an unused Clojure require only
   lints, and a caller that had to know which it was dealing with would hold
   the language knowledge the tier exists to own.

   `ops` is hive-shape's ImportOps: `{:remove [path] :add [path]}`, both
   optional, remove applied first."
  (-edit-imports [tier source ops]))

(defn edit-imports
  "Ask `tier` to apply `ops` to `source`'s dependency header.

   A tier that does not satisfy the protocol at all answers a Failure rather
   than throwing, so a caller can offer the verb conditionally without a
   `satisfies?` at every call site."
  [tier source ops]
  (if (satisfies? ILangImports tier)
    (-edit-imports tier source ops)
    {:error (str "tier " (pr-str (language tier)) " does not edit imports")
     :reason :no-imports-entry}))

(defprotocol ILangEdit
  "Addressing and editing declarations. Every method is PURE: source text in,
   candidate source text out, so a caller can preview and gate a whole edit
   before any byte lands."
  (declaration-extent [tier source line opts]
    "The inclusive line extent of the declaration starting at `line`.
     -> {:start-line n :end-line n} | {:error ... :reason ...}.
     opts: {:end-line n} is authoritative when supplied.")
  (edit-declaration [tier op source line new-text opts]
    "Apply edit operation `op` at `line`.
     -> {:ok true :source str :deleted-text str} | {:error ... :reason ...}.")
  (verify-source [tier source]
    "The tier's own postcondition gate over a candidate source.
     -> {:ok str} | {:error ... :reason ...}."))

(defprotocol ILangVerifyInput
  "An input-aware postcondition gate. Optional: a tier that cannot tell an
   unclean INPUT from a broken edit does not implement it, and
   `verify-source*` falls back to `verify-source`."
  (verify-source-input [tier source opts]
    "`verify-source` over a candidate, told the pre-edit source as
     opts {:input str}. -> {:ok str} | {:error ... :reason ...}, with
     :reason :input-not-formatted when the input was already unclean."))

(defn verify-source*
  "The tier's gate over candidate `source`, forwarding opts {:input
   pre-edit-source} when the tier is input-aware (`ILangVerifyInput`), else
   its plain `verify-source`."
  [tier source opts]
  (if (satisfies? ILangVerifyInput tier)
    (verify-source-input tier source opts)
    (verify-source tier source)))

(defn input-not-formatted?
  "True when a gate verdict blames the input, not the edit."
  [verdict]
  (= :input-not-formatted (:reason verdict)))

(defprotocol ILangEvidence
  "What a declaration's TYPES and BODY are, in the shapes the verification
   ladder reads: hive-shape's Contract (the declaration's own signature as
   one malli function schema), the provability judgement over it, and the
   kernel forms a proof session evals.

   Separate from the other roles because it is independently attainable: a
   tier that renders and edits but states no types stands at the structural
   rung, which is a limit and not a failure. `satisfies?` is the probe."
  (contract-of [tier decl]
    "Contract, nil when the tier states none for `decl`, or a Failure.")
  (provable-of [tier decl]
    "hive-shape's ProvableAnswer for `decl`, or a Failure.")
  (lift-of [tier decl]
    "hive-shape's LiftAnswer for `decl`, or a Failure."))

(defprotocol ITierSource
  "Where a tier comes from. Carto asks an ORDERED CHAIN of these; a new source
   is a new record in the chain, never an edit to the resolver."
  (tier-for [source path]
    "The tier claiming `path`, or nil."))

(defprotocol IWorkspace
  "The place an edit lands, and the index that must agree with it afterwards.

   One port rather than three: in this pipeline reading, writing and
   re-indexing always travel together, and a test double that answers one
   must answer all three or it is not standing in for anything."
  (read-source [ws file]
    "The file's current text, or {:error ...}.")
  (write-source! [ws file content] [ws file content expected-hash]
    "Write `content` to `file`. -> {:ok true} | {:error ...}.
     With `expected-hash` (the SHA-256 of the text the edit was planned
     from, as `read-source` answered it) the write is refused with
     {:error ... :reason :changed-after-read} and nothing is written when
     the file no longer holds that text.")
  (reindex! [ws scope]
    "Re-index `scope` so the index describes what was just written.
     -> a report map."))
