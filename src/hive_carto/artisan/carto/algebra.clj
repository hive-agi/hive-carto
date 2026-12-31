;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.algebra
  "Artisan-native aggregator for the patch-algebra surface.

   Canonical flat re-export of the CPPB-stratified `algebra/*` sub-namespaces
   (ARTISAN Phase 3b decomposition). Artisan-internal consumers
   (action-algebra) require THIS namespace instead of the legacy
   `hive-carto.carto-editing.patch-algebra` façade — reaching through that
   façade formed a context↔context round-trip
   (artisan → carto-editing.patch-algebra → artisan.carto.algebra.*).

   The legacy `carto-editing.patch-algebra` façade is retained as a thin shim
   for external callers until its removal milestone (2026-08-28)."
  (:require [hive-carto.artisan.carto.algebra.anchor :as anchor]
            [hive-carto.artisan.carto.algebra.cancellation :as cancellation]
            [hive-carto.artisan.carto.algebra.normal-form :as normal-form]
            [hive-carto.artisan.carto.algebra.commute :as commute]
            [hive-carto.artisan.carto.algebra.conflict :as conflict]
            [hive-carto.artisan.carto.algebra.compose :as compose]
            [hive-carto.artisan.carto.algebra.project :as project]
            [hive-carto.artisan.carto.algebra.subsumption :as subsumption]
            [hive-carto.artisan.carto.algebra.invert :as invert]))

;; =============================================================================
;; Public surface (originally public in the monolith).
;; =============================================================================

(def op-anchor                       #'anchor/op-anchor)
(def simplify                        #'cancellation/simplify)
(def canonicalize                    #'normal-form/canonicalize)
(def equiv?                          #'normal-form/equiv?)
(def commute?                        #'commute/commute?)
(def conflicts                       #'conflict/conflicts)
(def merge-patches                   #'compose/merge-patches)
(def project-by-file                 #'project/project-by-file)
(def group-by-file                   #'project/group-by-file)
(def subsumes?                       #'subsumption/subsumes?)
(def invert-syntactic                #'invert/invert-syntactic)

;; =============================================================================
;; Private surface (re-exported with private metadata to preserve the original
;; API contract; tests reach these via `@#'algebra/foo`).
;; =============================================================================

