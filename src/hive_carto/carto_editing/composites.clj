;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.composites
  "Façade for the carto-editing composites surface.

   The monolithic 1807-LOC composites.clj was decomposed in 2026-05 into
   CPPB-stratified files under `hive-carto.artisan.carto.*`:

     plan/ns-refs       — NS-decl introspection helpers
     plan/resolve-qns   — qn → file:line:form-text resolution
     plan/ns-form       — libspec + ns-form rendering
     plan/patch-build   — CartoPatch builders
     plan/alias         — alias resolution + visibility
     recipes/extract-ns — extract-namespace recipe
     recipes/rename     — rename-symbol recipe
     recipes/inline-form — inline-form recipe (AAMCP-F2b + v2a + v2b)
     recipes/prune-requires — prune-requires recipe

   This façade re-exports the public surface so existing callers continue
   to work unchanged. See `docs/adr/artisan-bounded-context.md`.

   Façade removal milestone: 2026-08-28."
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
(def single-file-rename   #'rename/single-file-rename)
(def parse-inlinable-defn #'inline-form/parse-inlinable-defn)
(def inline-call-sites    #'inline-form/inline-call-sites)
(def inline-form          #'inline-form/inline-form)
(def prune-requires       #'prune-requires/prune-requires)
