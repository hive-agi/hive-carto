;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.recipes
  "Artisan-native aggregator for the carto composites/recipes surface.

   Canonical flat re-export of the `plan/ns-refs` helpers and the
   `recipes/*` refactor recipes. Artisan-internal consumers (action-algebra)
   require THIS namespace instead of the legacy
   `hive-carto.carto-editing.composites` façade — reaching through that
   façade formed a context↔context round-trip
   (artisan → carto-editing.composites → artisan.carto.recipes.*).

   The legacy `carto-editing.composites` façade is retained as a thin shim
   for external callers until its removal milestone (2026-08-28)."
  (:require [hive-carto.artisan.carto.plan.ns-refs :as ns-refs]
            [hive-carto.artisan.carto.recipes.extract-ns :as extract-ns]
            [hive-carto.artisan.carto.recipes.rename :as rename]
            [hive-carto.artisan.carto.recipes.inline-form :as inline-form]
            [hive-carto.artisan.carto.recipes.prune-requires :as prune-requires]))

;; =============================================================================
;; ns-refs re-exports (plan/ns_refs.clj)
;; =============================================================================

(def ns->file-path        #'ns-refs/ns->file-path)
(def derive-alias         #'ns-refs/derive-alias)
(def publicize-form       #'ns-refs/publicize-form)
(def extract-ns-refs      #'ns-refs/extract-ns-refs)
(def extract-ns-requires  #'ns-refs/extract-ns-requires)

;; =============================================================================
;; Recipe re-exports
;; =============================================================================

(def extract-namespace    #'extract-ns/extract-namespace)
(def rename-in-form-text  #'rename/rename-in-form-text)
(def rename-symbol        #'rename/rename-symbol)
(def parse-inlinable-defn #'inline-form/parse-inlinable-defn)
(def inline-call-sites    #'inline-form/inline-call-sites)
(def inline-form          #'inline-form/inline-form)
(def prune-requires       #'prune-requires/prune-requires)
