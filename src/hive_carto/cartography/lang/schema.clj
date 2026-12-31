;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.lang.schema
  "Value objects of the foreign-tier edit path, as malli schemas.

   Data is inert and crosses every seam; behaviour does not. These are the
   only shapes the strata above exchange, and the `m/=>` contracts on the
   pipeline name these defs rather than restating their keys."
  (:require [malli.core :as m]))

(def ExtentSource
  "Which authority answered for a declaration's end line.

   Closed: an extent either came from the index or from the tier's own scan,
   and a third answer would be a new authority, not a new value."
  [:enum :index :scan])

(def EditOp
  "The edit operations carto's verbs ask a tier for."
  [:enum :replace :insert-after :delete])

(def Extent
  "A declaration's inclusive line extent."
  [:map
   [:start-line pos-int?]
   [:end-line pos-int?]])

(def ResolvedExtent
  "An extent plus the authority that produced its end line."
  [:map
   [:start-line pos-int?]
   [:end-line pos-int?]
   [:extent-source ExtentSource]])

(def Failure
  "Every refusal in this subsystem. `:reason` is the machine-readable half."
  [:map
   [:error :string]
   [:reason {:optional true} :keyword]])

(def ForeignTarget
  "A qn resolved to a declaration a foreign tier owns.

   `:end-line` is present only when the index recorded one — absent, never
   nil, so `not recorded` stays distinguishable from `not applicable`."
  [:map
   [:qn :string]
   [:file :string]
   [:line pos-int?]
   [:end-line {:optional true} pos-int?]
   [:tier :some]])

(def RenderedBody
  "What a caller's `:new-body` denoted, once resolved to source text."
  [:map
   [:text :string]
   [:rendered? :boolean]])

(def EditPlan
  "A candidate edit: the whole new file content, and what it took to get it.
   Nothing here has been written."
  [:map
   [:ok [:= true]]
   [:new-content :string]
   [:replaced-lines [:tuple pos-int? pos-int?]]
   [:extent-source ExtentSource]
   [:rendered? :boolean]
   [:verified? :boolean]
   [:deleted-text {:optional true} [:maybe :string]]])

(def ReadDeclaration
  "A declaration's own source text, with the extent it was cut from."
  [:map
   [:ok [:= true]]
   [:text :string]
   [:start-line pos-int?]
   [:end-line pos-int?]
   [:extent-source ExtentSource]])

(def TxOp
  "One operation of a foreign refactor transaction, as the caller spells it.
   `:new-body` is required for a write and an insert and absent for a delete."
  [:map
   [:op       [:enum :write-form :insert-form :delete-form]]
   [:qn       :string]
   [:new-body {:optional true} [:maybe :string]]])

(def TxPlan
  "Every file a transaction would write, planned pure and gated by the tier's
   own formatter, and the per-op record of what each op did to which file.
   Nothing here has been written."
  [:map
   [:ok       [:= true]]
   [:files    [:map-of :string :string]]
   [:ops      [:sequential [:map
                            [:op             [:enum :write-form :insert-form :delete-form]]
                            [:qn             :string]
                            [:file           :string]
                            [:replaced-lines [:tuple pos-int? pos-int?]]
                            [:rendered?      :boolean]]]]
   [:verified? :boolean]])

(def EdgeDiff
  "What changed in a module's graph between two index answers, once the
   edges an operation owns and the ones the caller declared are removed:
   what is left is a violation of the isomorphism the transaction promised."
  [:map
   [:added      [:sequential [:tuple :string :string :keyword]]]
   [:removed    [:sequential [:tuple :string :string :keyword]]]
   [:violations [:sequential [:tuple :string :string :keyword]]]
   [:ok         :boolean]])

(defn failure?
  "True for the refusal shape. The one place the discriminator is spelled."
  [v]
  (and (map? v) (contains? v :error)))

(m/=> failure? [:=> [:cat :any] :boolean])
