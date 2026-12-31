;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.macro-semantics.schema
  "L0 value objects for macro grammars — the naming rule that turns a macro
   call site into an addressable carto form.

   A grammar says WHICH argument names the form, HOW that argument is spelled,
   and HOW the resulting form is addressed. Provenance says which evidence
   produced it; `origin-rank` orders that evidence, strongest last."
  (:require [malli.core :as m]))

(def NameStyle
  "How the naming argument of a macro call site is spelled."
  [:enum :symbol :keyword :string :source])

(def AddressStyle
  "How a named form is addressed. `:qualified` — the name IS the definition's
   name (`ns/name`). `:typed` — head-qualified (`ns/head:name`), with the bare
   spellings also claimed. `:reference` — the form NAMES a definition it does
   not introduce, so only the typed spellings are claimed and the subject's own
   address is left to the subject."
  [:enum :qualified :typed :reference])

(def MacroGrammar
  "Positional naming grammar of one macro head."
  [:map {:closed true}
   [:type :keyword]
   [:name-index [:int {:min 0}]]
   [:name-style NameStyle]
   [:address-style AddressStyle]])

(def origin-rank
  "Evidence strength per origin. A grammar from a stronger origin replaces one
   from a weaker origin; equal origins keep the incumbent."
  {:arglist  0
   :lint-as  1
   :project  2
   :declared 3})

(def Origin
  "Evidence that produced a grammar."
  (into [:enum] (sort-by origin-rank (keys origin-rank))))

(def Provenance
  [:map {:closed true}
   [:origin Origin]
   [:detail {:optional true} [:maybe :string]]])

(def Registration
  "One macro head bound to a grammar, with the evidence behind it."
  [:map {:closed true}
   [:head :symbol]
   [:grammar MacroGrammar]
   [:provenance Provenance]])

(def Registrations
  "Winning registration per macro head."
  [:map-of :symbol Registration])

(defn registration?
  "True when x conforms to Registration."
  [x]
  (m/validate Registration x))

(m/=> registration? [:=> [:cat :any] :boolean])
