(ns ^:typed.clojure hive-carto.cartography.types.schema
  "Malli value objects for cross-language type/schema discovery (ITypeDialect).

   Data only: no fn calls, so the namespace carries no `m/=>` spine and stays
   checkable by the :typed rung."
  (:require [hive-carto.cartography.verify.vocabulary :as vocab]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(def Tier
  "The CARTO-VERIFY ladder rung a type fact is EVIDENCE for. Registry-backed:
   this is the SAME vocabulary the certificate ladder uses, so a rung
   registered through `verify.vocabulary/register-tier!` is a valid tier here
   without an edit."
  vocab/Tier)

(def TypeKind
  "What KIND of type-ish thing a fact names — :contract, :schema, :alias,
   :annotation, :protocol, :record, :interface, :class, :type, :kernel, ...

   Deliberately OPEN (a keyword, not an enum). A dialect for a language carto
   has never parsed brings its own kinds, and closing the set here would make
   adding one a core edit."
  :keyword)

(def TypeCandidate
  "One construct, normalized across tiers, offered to the dialect chain.

   The tiers hand the port different things, the Clojure tier a read FORM,
   the polyglot tier an engine row with a label and no source, a foreign
   language tier a parsed declaration with the facts its tier already
   stated, so every key but :qn is optional and a dialect must tolerate its
   absence.

     :form-type  head-symbol name (\"def\", \"defalias\", \"=>\") or engine kind
     :head-ns    namespace part of the head symbol (\"t\", \"s\", \"m\"), when any
     :label      raw polyglot engine label (\"Interface\", \"Enum\"), when any
     :form       the READ form, when the candidate came from source
     :text       source text, when the candidate carried it instead
     :contract   a foreign tier's Contract for the declaration, when the
                 source leg asked for one
     :provable   hive-shape's ProvableAnswer beside it, when asked
     :proof      the ansatz artifact reference discharging the declaration's
                 foreign law, when the proof index holds one

   Open map: a tier that knows more may pass more."
  [:map
   [:qn        [:maybe :string]]
   [:name      {:optional true} [:maybe :string]]
   [:ns        {:optional true} [:maybe :string]]
   [:form-type {:optional true} [:maybe :string]]
   [:head-ns   {:optional true} [:maybe :string]]
   [:label     {:optional true} [:maybe :string]]
   [:lang      {:optional true} [:maybe :string]]
   [:file      {:optional true} [:maybe :string]]
   [:line      {:optional true} [:maybe :int]]
   [:form      {:optional true} :any]
   [:text      {:optional true} [:maybe :string]]
   [:contract  {:optional true} [:maybe :map]]
   [:provable  {:optional true} [:maybe :map]]
   [:proof     {:optional true} [:maybe :map]]])

(def TypeFact
  "What a dialect asserts about a candidate it recognized.

     :subject     what a CONTRACT constrains (\"ns/fn\"); nil for a definition
     :references  other type names this one composes, when the dialect can
                  see them
     :tier        the ladder rung this fact is evidence for
     :source      :index when the candidate came from the carto index,
                  :source when it was read from the file
     :provable?   for a FOREIGN contract, whether hive-shape judged the
                  declaration inside the kernel fragment; absent when the
                  question was never asked
     :reasons     the judgement's named reasons, empty when provable
     :unmapped    type spellings the tier could not map, each an :any hole
                  in :schema"
  [:map
   [:dialect    :keyword]
   [:type-kind  :keyword]
   [:tier       Tier]
   [:qn         [:maybe :string]]
   [:name       {:optional true} [:maybe :string]]
   [:ns         {:optional true} [:maybe :string]]
   [:subject    {:optional true} [:maybe :string]]
   [:lang       {:optional true} [:maybe :string]]
   [:file       {:optional true} [:maybe :string]]
   [:line       {:optional true} [:maybe :int]]
   [:source     {:optional true} [:maybe :keyword]]
   [:references {:optional true} [:sequential :string]]
   [:provable?  {:optional true} :boolean]
   [:reasons    {:optional true} [:sequential :keyword]]
   [:unmapped   {:optional true} [:sequential :string]]])

(def LadderProfile
  "Static ladder standing for the facts in an answer.

   :evidence counts facts per rung and is TOTAL over `ladder-order` — a rung
   with nothing reads 0, never absent, so \"no evidence\" and \"never measured\"
   stay distinguishable. :highest is the strongest rung carrying any.

   :evidence/rung is always :static-index: this is what the INDEX and the
   SOURCE say, not what a verifier ran. A discharged certificate is a
   strictly stronger claim and comes from `verify`, never from here."
  [:map {:closed true}
   [:order         [:sequential :keyword]]
   [:evidence      [:map-of :keyword :int]]
   [:highest       [:maybe :keyword]]
   [:evidence/rung :keyword]])
