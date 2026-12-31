;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.multi.schema
  "Value objects of the carto batch subsystem, as malli schemas.

   These are the ubiquitous language every other layer speaks: an OpSpec is
   what a caller wrote, a NormalizedOp is what the grammar layer produced, an
   OpRow is what one dispatch answered with, a BatchReport is what the whole
   batch answered with. Nothing here is a wire format - `multi.envelope` owns
   the MCP envelope.

   The schemas carry the coverage: `hive-schemas.test/deftrifecta-from-schema`
   synthesizes property + mutation facets from them, so tightening a schema
   tightens the tests."
  (:require [malli.core :as m]))

;; =============================================================================
;; Caller-facing
;; =============================================================================

(def CommandToken
  "What a caller may write where a command name is expected."
  [:or :string :keyword :symbol])

(def OpSpec
  "One op exactly as a caller wrote it, in any admitted spelling."
  [:or
   CommandToken
   [:map {:closed false} [:command {:optional true} :any]]
   [:sequential :any]])

(def NormalizedOp
  "An OpSpec after the grammar layer has read it. :canonical is filled by
   validation, not by normalization."
  [:map {:closed false}
   [:command :string]
   [:params [:map-of :keyword :any]]
   [:id {:optional true} :any]
   [:canonical {:optional true} [:maybe :string]]])

(def GrammarError
  "A refusal produced by the grammar layer. Carries prose a caller can act on."
  [:map {:closed false} [:error :string]])

;; =============================================================================
;; Results
;; =============================================================================

(def OpRow
  "One op's outcome. :i is the op's index in the batch and is always present,
   so a row is attributable even when rows are collected out of order.

   :selected and :select-missed appear only when the op carried a :select;
   :result is then the projection, keyed by the path strings the caller wrote."
  [:map {:closed false}
   [:i :int]
   [:command [:maybe :string]]
   [:ok? :boolean]
   [:ms {:optional true} :int]
   [:id {:optional true} :any]
   [:result {:optional true} :any]
   [:error {:optional true} :string]
   [:selected {:optional true} [:sequential :string]]
   [:select-missed {:optional true} [:sequential :string]]])

(def BatchReport
  "The whole batch's outcome, before it is wrapped for the wire."
  [:map {:closed false}
   [:command [:= "multi"]]
   [:count :int]
   [:ok :int]
   [:failed :int]
   [:ms :int]
   [:parallel? :boolean]
   [:results [:sequential OpRow]]
   [:shared {:optional true} [:sequential :string]]
   [:strategy {:optional true} :keyword]
   [:parallel-refused {:optional true} :string]
   [:stopped-after {:optional true} :int]
   [:not-run {:optional true} :int]
   [:hint {:optional true} :string]])

;; =============================================================================
;; Predicates (used at layer seams, and by the trifecta as oracles)
;; =============================================================================

(defn normalized-op?
  "True when `x` conforms to NormalizedOp."
  [x]
  (m/validate NormalizedOp x))

(defn grammar-error?
  "True when `x` is a grammar refusal rather than a value."
  [x]
  (m/validate GrammarError x))

(defn op-row?
  "True when `x` conforms to OpRow."
  [x]
  (m/validate OpRow x))

(defn batch-report?
  "True when `x` conforms to BatchReport."
  [x]
  (m/validate BatchReport x))
