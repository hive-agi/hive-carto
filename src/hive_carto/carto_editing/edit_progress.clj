;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)
(ns hive-carto.carto-editing.edit-progress
  "Call-local receipt carried into the worker thread. The dispatch boundary
   owns the atom; the write boundary records milestones before reindexing.
   A deadline while a write is in flight is UNKNOWN, never 'not applied'.")

(def ^:dynamic *receipt*
  "nil, or the call's write receipt: an atom holding nil until the write
   boundary records what landed, then the receipt map ({:applied? :journaled?
   :commit-id :file :scope ...}, or a refusal) with the post-write pass's
   ReindexOutcome under :index-outcome. Bound by the carto dispatch boundary
   for a raw-splice call and conveyed into its worker; a call that ends
   before its handler answers is answered from it."
  nil)

(def ^:dynamic *call-timeout-ms*
  "Resolved call budget supplied by the carto boundary; nil means unbounded."
  nil)
