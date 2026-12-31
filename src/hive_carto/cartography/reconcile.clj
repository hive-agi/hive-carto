;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.reconcile
  "Root façade for mark-and-sweep reconciliation of stale cartography —
   making the index match the territory after deletes/renames.

   Two leaves, one per backend:
   - reconcile.edges   — stale KG edges in the :carto slot (deterministic
                         edge ids, timestamp mark-and-sweep).
   - reconcile.entries — stale form-index SNIPPET rows in the vectordb
                         :carto store (qn ghosts after file/form deletion).

   Callers depend on this root; the leaves hold the backend specifics."
  (:require [hive-carto.cartography.reconcile.edges :as edges]
            [hive-carto.cartography.reconcile.entries :as entries]))

;; -- edges leaf --------------------------------------------------------------
(def sweep-full-scope!  #'edges/sweep-full-scope!)
(def sweep-files!       #'edges/sweep-files!)
(def retract-superseded-aggregate-edges!
  #'edges/retract-superseded-aggregate-edges!)
(def retract-superseded-located-aggregate-edges!
  #'edges/retract-superseded-located-aggregate-edges!)

;; -- entries leaf ------------------------------------------------------------
(def retract-file-snippets! #'entries/retract-file-snippets!)

(def retract-stale-by-ns!    #'entries/retract-stale-by-ns!)
(def sweep-deleted-files!    #'entries/sweep-deleted-files!)
