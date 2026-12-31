;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan-state
  "KG-backed persistence for cartography scan-state.

   Carto operates on two stores by design:
     - Snippets (forms + embeddings + semantic-grep)  → :carto memory slot
       (typically qdrant via hive-qdrant addon)
     - Code graph (form↔form relations + scan-state) → KG backend
       (datahike default; datalevin/datascript supported)

   The scan-state blob (`{:status :started-at :result :error}`, keyed by
   project-id) is plain metadata — no embeddings needed — so it lives on
   the KG side. Previously it was persisted via carto-facade against the
   :carto slot, which made carto-state evaporate whenever qdrant was
   unavailable (catchup `:readiness empty` despite intact KG edges).

   Schema attrs registered into the KG schema extension registry, mirrored
   in resources/hive_knowledge/norms/kg/103-carto-scan-state-schema.edn so
   Datahike `ensure-norms!` materializes them on first connect."
  (:require [hive-carto.runtime.ports :as ports]))

(def scan-state-schema
  "DataScript schema for carto scan-state. Mirrored in norms/kg/103-*.edn
   for Datahike write-mode flexibility."
  {:carto.scan-state/project-id {:db/unique :db.unique/identity
                                 :db/doc "Project scope identifier — one scan-state entity per project."}
   :carto.scan-state/content    {:db/doc "EDN-encoded scan-state map."}
   :carto.scan-state/updated-at {:db/doc "Last write timestamp."}})

(defn register-schema!
  "Register carto scan-state schema into the KG extension registry.
   Called at hive-knowledge addon init, before the KG store is first accessed."
  []
  (ports/invoke-or :kg/register-schema! nil scan-state-schema))
