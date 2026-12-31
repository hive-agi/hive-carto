;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.repository.temporal
  "TemporalCartoRepo: an ITemporalCartoRead impl over any ITemporalKGStore.

     as-of   — run a portable Datalog spec against the db AS-OF a tx-id/Date
     history — the assert/retract timeline of one entity's datoms (by :kg-edge/id)

   Pure reads, never mutates. Errors are typed (:carto/temporal-failed)."
  (:require [hive-spi.kg.protocol :as kg]
            [hive-dsl.result :as r]
            [hive-carto.cartography.repository :as repo]))

(defn- spec->datalog+inputs
  "Accept either a registry-style {:datalog :inputs} spec or a bare datalog
   vector. Returns [datalog inputs]."
  [spec]
  (if (map? spec)
    [(:datalog spec) (:inputs spec [])]
    [spec []]))

(defrecord TemporalCartoRepo [store]
  repo/ITemporalCartoRead
  (as-of [_ spec tx-or-time]
    (r/try-effect* :carto/temporal-failed
      (let [[datalog inputs] (spec->datalog+inputs spec)
            res (kg/query-as-of store tx-or-time datalog inputs)]
        {:results (cond (nil? res) [] (coll? res) (vec res) :else [res])
         :as-of   tx-or-time})))
  (history [_ entity-id]
    (r/try-effect* :carto/temporal-failed
      (let [datoms (kg/query-history store
                                     '[:find ?a ?v ?tx ?added
                                       :in $ ?lookup
                                       :where [?e :kg-edge/id ?lookup]
                                              [?e ?a ?v ?tx ?added]]
                                     [entity-id])]
        {:entity  entity-id
         :history (->> datoms (sort-by (fn [d] [(nth d 2) (str (nth d 0))])) vec)}))))

(defn ->temporal-repo
  "Construct a TemporalCartoRepo over `store`, an ITemporalKGStore holding the
   bitemporal carto/KG graph. The repo only reads it."
  [store]
  (->TemporalCartoRepo store))
