;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.locate-leaf.schema
  "Malli value objects for dialect-polymorphic qn->leaf location.
   Single source: drives the m/=> contracts AND the synthesized tests
   (hive-schemas.test). Design rationale: hive memory (carto-lang-addons,
   locate-leaf decision)."
  (:require [malli.core :as m]))

(def Qn
  "A carto qualified name: <pseudo-ns>/<name>. The name part of an edn qn is
   a '>'-joined encode-seg key path (never contains '/')."
  [:string {:min 3}])

(def KeyPath
  "Encoded edn key path — parse-edn-tree node :name ('>'-joined segments)."
  [:string {:min 1}])

(def LeafPos
  "Position of one located map entry inside an edn source string."
  [:map {:closed true}
   [:key-line pos-int?]
   [:key-col  pos-int?]
   [:val-line pos-int?]
   [:val-col  pos-int?]
   [:key-str  [:string {:min 1}]]
   [:val-str  [:string {:min 1}]]])

(def LeafLoc
  "A resolved editable location. :leaf? true marks a SUB-form target whose
   :target-line/:target-col feed splice-sexp-at (inline-patch); absent for
   whole-top-level-form targets (:default dialect semantics)."
  [:map {:closed true}
   [:file      [:string {:min 1}]]
   [:line      pos-int?]
   [:col       pos-int?]
   [:form-text [:string {:min 1}]]
   [:leaf?       {:optional true} :boolean]
   [:target-line {:optional true} pos-int?]
   [:target-col  {:optional true} pos-int?]])

(def CartoEntry
  "The carto KG entry consulted for dispatch — permissive at the boundary
   (MCP-shaped), only :tags is contractual."
  [:map
   [:tags [:sequential :string]]])

;; =============================================================================
;; Contract spine (m/=>)
;; =============================================================================

(m/=> hive-shape.parse.edn/locate-key-path
      [:function
       [:=> [:cat :string KeyPath] [:maybe LeafPos]]
       [:=> [:cat :string KeyPath [:maybe [:map [:max-depth {:optional true} pos-int?]]]]
        [:maybe LeafPos]]])

(m/=> hive-carto.carto-editing.locate-leaf/qn->key-path
      [:=> [:cat Qn] KeyPath])