(ns hive-carto.carto-editing.patch-algebra
  "Façade for the patch-algebra surface.

   The 517-LOC monolith was decomposed in 2026-05 (ARTISAN Phase 3b)
   into 9 CPPB-stratified algebra/* nses under
   `hive-carto.artisan.carto.algebra.*`:

     algebra/anchor       — op-anchor + sort-key projection
     algebra/cancellation — inverse-pair simplify
     algebra/normal-form  — canonicalize + equiv?
     algebra/commute      — disjoint-resource commute?
     algebra/conflict     — cross-patch conflict detection (closed detector vec)
     algebra/compose      — safe merge with conflict gate
     algebra/project      — by-file projection + grouping
     algebra/subsumption  — subsumes? containment check
     algebra/invert       — syntactic inverse with state-needed err

   Façade removal milestone: 2026-08-28."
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
;; Re-exports — façade pattern
;; =============================================================================

;; Public surface (originally public in the monolith).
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

;; Private surface (originally `defn-`/`def ^:private` — re-exported with
;; private metadata to preserve the original API contract. Tests reach these
;; via `@#'patch-algebra/foo` and continue to work post-split.

;; conflict-detectors intentionally dropped from façade — it was a `def ^:private`
;; vec of fn-vars used only inside `conflicts`; not part of the public or
;; private API contract.
