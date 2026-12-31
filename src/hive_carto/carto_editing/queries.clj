;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.queries
  "Façade for the carto-editing read-path surface.

   The monolithic 1538-LOC queries.clj was decomposed in 2026-05 into
   CPPB-stratified files under `hive-carto.artisan.carto.read.*`:

     read/resolve       — try-resolve, query-memory, snippet→location,
                          resolve-qn-raw, resolve-qn, default-resolver
     read/edge-helpers  — slot-query, edges-grouped, batch-get-edges-*,
                          union-edges, relation-pred, select-neighbors,
                          normalize-ids, edge->row, entry-ids-of
     read/definition    — carto-definition
     read/callers       — carto-callers
     read/callees       — carto-callees + batch-call-edges-by-qn
     read/implements    — carto-implements
     read/search        — carto-search + ns-pattern->matcher
     read/cut-edges     — compute-cut-edges + CutEdge ADT
     read/verify-iso    — verify-isomorphism + IsoFault ADT

   This façade re-exports the public surface so existing callers continue
   to work unchanged. See `docs/adr/artisan-bounded-context.md`.

   Façade removal milestone: 2026-08-28."
  (:require [hive-carto.artisan.carto.read.resolve :as resolve]
            [hive-carto.artisan.carto.read.edge-helpers :as edges]
            [hive-carto.artisan.carto.read.definition :as defin]
            [hive-carto.artisan.carto.read.callers :as callers]
            [hive-carto.artisan.carto.read.callees :as callees]
            [hive-carto.artisan.carto.read.implements :as implements]
            [hive-carto.artisan.carto.read.search :as search]
            [hive-carto.artisan.carto.read.cut-edges :as cut-edges]
            [hive-carto.artisan.carto.read.schema :as schema]
            [hive-carto.artisan.carto.read.verify-iso :as verify-iso]
            [hive-carto.artisan.carto.read.implementers :as implementers-in]))

;; =============================================================================
;; Resolution surface
;; =============================================================================

(def resolve-qn        #'resolve/resolve-qn)
(def default-resolver  resolve/default-resolver)

;; =============================================================================
;; Edge helpers (re-exported for adjacent ns consumers)
;; =============================================================================

(def entry-ids-of      #'edges/entry-ids-of)
(def union-edges       #'edges/union-edges)
(def relation-pred     #'edges/relation-pred)
(def not-endpoint-in?  #'edges/not-endpoint-in?)
(def select-neighbors  #'edges/select-neighbors)

;; =============================================================================
;; Carto read tools (the 7 carto_* MCP entrypoints)
;; =============================================================================

(def carto-definition       #'defin/carto-definition)
(def carto-source           #'defin/carto-source)
(def body-elided?           #'defin/body-elided?)
(def carto-callers          #'callers/carto-callers)
(def carto-callees          #'callees/carto-callees)
(def batch-call-edges-by-qn #'callees/batch-call-edges-by-qn)
(def carto-implements       #'implements/carto-implements)

(def carto-implementers     #'implementers-in/carto-implementers)
(def schemas-of             #'schema/schemas-of)
(def carto-search           #'search/carto-search)
(def compute-cut-edges      #'cut-edges/compute-cut-edges)
(def verify-isomorphism     #'verify-iso/verify-isomorphism)
(def iso-fault              #'verify-iso/iso-fault)
(def cut-edge               #'cut-edges/cut-edge)
(def edges-around-qns       #'verify-iso/edges-around-qns)
