;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.patterns.schema
  "Value objects for the named-pattern library — the saved queries that give a
   house rule one name and one answer.

   Rationale: an earlier design decision and the [CARTO-QUERY] epic
   20260615030251-1396fb2a."
  (:require [malli.core :as m]))

;; =============================================================================
;; Pattern definition
;; =============================================================================

(def PatternKind
  "The engine that answers a pattern. Deliberately a bare keyword and NOT an
   enum: `patterns.core/run-kind` is a multimethod, so an addon may register a
   kind this namespace never heard of. What ships is `:structural` and
   `:detector`; what is ALLOWED is whatever has a method."
  :keyword)

(def Pattern
  "One named house rule.

   Kind-specific keys are optional here and validated by the kind's own method —
   a closed map would make the schema a second, competing definition of what
   each kind needs."
  [:map {:closed false}
   [:key :keyword]
   [:name :string]
   [:description :string]
   [:kind PatternKind]
   [:tags {:optional true} [:vector :string]]
   ;; :structural — one or more s-expression templates, results concatenated
   [:patterns {:optional true} [:vector :any]]
   ;; :structural — extra path fragments whose source DEFINES rather than
   ;; violates this pattern; merged with the engine's defaults
   [:exclude-paths {:optional true} [:vector :string]]
   ;; :detector — the registered carto detector key this delegates to
   [:detector {:optional true} :string]
   ;; extra params forwarded to the backing engine
   [:params {:optional true} [:map-of :keyword :any]]])

(def PatternSummary
  "The listing projection — what `patterns list` shows without running anything."
  [:map {:closed false}
   [:key :keyword]
   [:name :string]
   [:description :string]
   [:kind PatternKind]
   [:tags {:optional true} [:vector :string]]])

;; =============================================================================
;; Results
;; =============================================================================

(def PatternHit
  "One offending site. Modelled permissively: a `:structural` hit is a source
   location, a `:detector` hit is a ranked qn, and flattening them into one
   closed shape would lose what each engine actually knows."
  [:map {:closed false}
   [:file {:optional true} [:maybe :string]]
   [:line {:optional true} [:maybe :int]]
   [:col {:optional true} [:maybe :int]]
   [:qn {:optional true} [:maybe :string]]
   [:match-str {:optional true} [:maybe :string]]
   [:bindings {:optional true} [:maybe [:map-of :keyword :string]]]
   [:confidence {:optional true} [:maybe :double]]])

(def PatternRun
  "What running one named pattern returns, on either surface."
  [:map {:closed false}
   [:pattern :keyword]
   [:kind PatternKind]
   [:scope :string]
   [:count :int]
   [:hits [:vector PatternHit]]])

;; =============================================================================
;; Validators
;; =============================================================================

(defn valid-pattern?
  "True when `x` conforms to `Pattern`."
  [x]
  (m/validate Pattern x))

(defn explain-pattern-entry
  "Malli explanation for a non-conforming pattern entry, or nil when it conforms."
  [x]
  (m/explain Pattern x))

(m/=> valid-pattern? [:=> [:cat :any] :boolean])
