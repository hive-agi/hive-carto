;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.protocols
  "Small interfaces (ISP) for the carto read path.

   Extracts the qn -> snippet-entry resolution contract out of
   `hive-carto.carto-editing.queries` so the carto_* read tools can be
   exercised end-to-end against stub resolvers without reaching Milvus or
   the knowledge graph. The single live implementation (`default-resolver`
   in `queries.clj`) delegates to the private `resolve-qn-raw` helper."
  (:require [malli.core :as m]))

(def EntryResolution
  "Shape returned by ISnippetResolver.resolve-qn.

   - `:qn`        — the canonical qualified name that was looked up.
   - `:entry-id`  — the id of the FIRST matching snippet entry (kept for
                    callers that only need a single id).
   - `:entry-ids` — ALL snippet entry ids matching the `qn:` tag, including
                    duplicates introduced by legacy dedup regressions.
                    Edge-lookups MUST union across this vector so that a
                    refreshed snippet row whose :id differs from the
                    original does not silently lose its KG edges.
   - `:snippet`   — optional raw carto snippet map (entry record).
   - `:location`  — optional `{:file :line :col :form-text}` derived via
                    structural.core/extract-form."
  [:map
   [:qn string?]
   [:entry-id string?]
   [:entry-ids [:vector string?]]
   [:snippet {:optional true} [:maybe map?]]
   [:location {:optional true} [:maybe [:map
                                        [:file {:optional true} [:maybe string?]]
                                        [:line {:optional true} [:maybe int?]]
                                        [:col {:optional true} [:maybe int?]]
                                        [:form-text {:optional true} [:maybe string?]]]]]])

(defprotocol ISnippetResolver
  "Resolve a qualified name to snippet entry metadata. Implementations
   MUST set :entry-ids to ALL duplicate snippet rows matching the qn-tag,
   not just the first — callers depend on this for duplicate-tolerant
   edge lookups."
  (resolve-qn [this qn scope]
    "Return a map conforming to EntryResolution, or nil on miss."))

(defprotocol IKgTransactionPlanner
  "Convert resolved cartography intent into a pure KG transaction plan."
  (plan-kg-tx [this intent resolved-world]
    "Return canonical KG tx data. Must not perform IO."))

(defprotocol IStructuralPatchCompiler
  "Compile a KG transaction plan into CartoPatch data."
  (compile-structural-patch [this kg-plan]
    "Return a CartoPatch value. Must not perform IO."))

(defprotocol IIoEffectCompiler
  "Compile patch data into hive-system IO effect descriptions."
  (compile-io-effects [this patch-plan opts]
    "Return pure effect descriptors for later interpretation."))

(defprotocol IRefactorVerifier
  "Verify projected IO effects before a KG tx is committed."
  (verify-refactor [this kg-plan patch-plan io-effects opts]
    "Return {:ok true ...} or {:ok false :error ...}."))

(defn valid-resolution?
  "Predicate helper for tests / preconditions: true iff `x` conforms to
   the `EntryResolution` malli schema."
  [x]
  (m/validate EntryResolution x))
