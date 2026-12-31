;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.patch
  "DEPRECATED re-export shim — the CartoPatch ADT was relocated to
   `hive-carto.artisan.carto.kernel.patch` (ARTISAN-T6-V2).

   Retained so legacy carto-editing consumers and external callers keep
   working unchanged. `CartoPatch` re-exports the kernel's type-meta value,
   so `(adt-case patch/CartoPatch …)` through this alias resolves identically.

   Removal milestone: 2026-08-28."
  (:require [hive-carto.artisan.carto.kernel.patch :as k]
            [hive-carto.artisan.carto.kernel.target :as target]))

;; ADT type-ref — value is the type-meta map {:type :variants :schemas}; copying
;; it preserves adt-case exhaustiveness through this alias.
(def CartoPatch    k/CartoPatch)

;; Constructor + monoid surface
(def carto-patch   #'k/carto-patch)
(def empty-patch   k/empty-patch)
(def concat-patch  #'k/concat-patch)

;; Query / render helpers
(def flatten-patch #'k/flatten-patch)
(def patch-files   #'k/patch-files)
(def patch-count   #'k/patch-count)
(def patch-summary #'k/patch-summary)

(def patch->tx-data #'k/patch->tx-data)
(def render-preview #'k/render-preview)

;; Target surface
(def CodeTarget target/CodeTarget)
(def code-target #'target/code-target)
(def code-target? #'target/code-target?)
(def qn-target #'target/qn-target)
(def file-position-target #'target/file-position-target)
(def form-id-target #'target/form-id-target)
(def dispatch-target #'target/dispatch-target)
(def ns-form-target #'target/ns-form-target)
(def coerce-target #'target/coerce-target)
(def attach-target #'target/attach-target)
(def target-qn #'target/target-qn)
(def target-full-qn #'target/target-full-qn)
(def target-form-name #'target/target-form-name)
(def target-file #'target/target-file)
(def target-line #'target/target-line)
(def target-col #'target/target-col)
(def target-entry-id #'target/target-entry-id)
(def target-dispatch #'target/target-dispatch)
(def target->legacy-map #'target/target->legacy-map)
(def op-target #'k/op-target)
(def op-qn #'k/op-qn)
(def op-form-name #'k/op-form-name)
(def op-file #'k/op-file)