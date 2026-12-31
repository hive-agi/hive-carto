;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.algebra.schema
  "Value-object schemas shared by the patch-algebra function contracts
   (`hive-carto.artisan.carto.algebra.*`).

   One term, one schema: the patch value objects come from `kernel.patch`
   (`CartoPatchSchema`, `AtomicPatchOp`); this namespace only adds the shapes
   the algebra itself produces (anchor, conflict, Result). Each was checked
   against the real call sites (`merge-patches`, `canonicalize`, `conflicts`)."
  (:require [hive-carto.artisan.carto.kernel.patch :as patch]))

(def Patch
  "Any CartoPatch value (atomic, concat or empty)."
  patch/CartoPatchSchema)

(def Anchor
  "Addressing key of an atomic op: its variant plus the resource it targets."
  [:map {:closed false} [:variant :keyword]])

(def IndexedOp
  "An atomic op paired with its position in the flattened patch."
  [:tuple :int Patch])

(def Conflict
  "One cross-patch conflict record, as emitted by `conflict/conflicts`."
  [:map
   [:type :keyword]
   [:a-op :map]
   [:b-op :map]
   [:detail :string]
   [:anchor :map]])

(def PatchResult
  "`r/ok` carrying `{:patch P}`, or `r/err` with a keyword error and payload."
  [:or
   [:map [:ok [:map [:patch Patch]]]]
   [:map [:error :keyword]]])
