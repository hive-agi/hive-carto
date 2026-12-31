;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.vectordb.delete
  "Deletes from the :carto store: one id, or many with per-entry outcomes.
   Many ids go through the store's batch delete port (hive-spi
   IMemoryStoreBatchDelete) when it has one, else through bounded
   concurrent per-id deletes."
  (:require [hive-spi.memory.ports :as memory]
            [hive-weave.parallel :as wp]
            [hive-spi.log.ports :as log]
            [hive-carto.cartography.delete-outcome :as delete-outcome]
            [hive-carto.cartography.vectordb-paging :as paging]
            [hive-carto.cartography.vectordb.base :as base]
            [hive-carto.cartography.vectordb.ids :as vids]))

(defn delete-entry!
  "Delete a carto snippet from the :carto backend."
  [id]
  (base/noting-write nil #(memory/delete-entry! (base/carto-store) id)))

(def ^:private batch-delete-chunk
  "Ids per batch delete round trip. 500 points per Qdrant delete stays far
   inside the gRPC message bound and the write deadline."
  500)

(defn- per-id-deletes
  "[id outcome] for every id of `ids`, one delete-entry! each, 12 at a time
   (bounded, as `index-memory-entries!` bounds its upserts). nil outcome:
   that delete timed out."
  [store ids]
  (let [one (fn [id]
              (try
                (let [result (memory/delete-entry! store id)]
                  (if (delete-outcome/failed? result)
                    {:id id :failed {:id id :result result}}
                    {:id id}))
                (catch Throwable t
                  {:id id :failed {:id id :error (ex-message t)}})))]
    (map vector ids
         (wp/bounded-pmap {:concurrency 12 :timeout-ms 30000 :fallback nil}
                          one ids))))

(defn- batch-deletes
  "[id outcome] for every id of `ids` through the store's batch delete
   `delete-many` (hive-spi IMemoryStoreBatchDelete), one round trip per
   `batch-delete-chunk` ids. Each result is read as delete-entry!'s would
   be. A chunk whose round trip throws falls back to `per-id-deletes`, so
   one bad chunk does not cost the ids a per-id delete would have removed."
  [store delete-many ids]
  (mapcat (fn [chunk]
            (let [results (try (delete-many store chunk)
                               (catch Throwable t
                                 (log/warn "carto delete-entries!: batch delete failed, deleting per id:"
                                           (ex-message t))
                                 nil))]
              (if (and (sequential? results) (= (count results) (count chunk)))
                (map (fn [id result]
                       [id (if (delete-outcome/failed? result)
                             {:id id :failed {:id id :result result}}
                             {:id id})])
                     chunk results)
                (per-id-deletes store chunk))))
          (partition-all batch-delete-chunk ids)))

(defn delete-entries!
  "Delete carto snippets by ID and return per-entry outcomes.

   `ids` is any collection accepted by `distinct-ids`. Returns
   {:requested n :deleted n :deleted-ids [..] :failed [{:id .. :error ..}]};
   a per-entry throw is captured into :failed, never propagated; outcomes
   keep the order of `ids`.

   A store with the hive-spi batch delete port (IMemoryStoreBatchDelete,
   resolved by name, so a hive-spi build without it degrades here) deletes
   `batch-delete-chunk` ids per round trip. Any other store gets the per-id
   deletes, run concurrently and bounded."
  [ids]
  (let [store       (base/carto-store)
        ids         (vids/distinct-ids ids)
        delete-many (paging/batch-delete-fn store)]
    (base/noting-write
     nil
     (fn []
       (reduce
        (fn [summary [id outcome]]
          (cond
            (nil? outcome)     (update summary :failed conj {:id id :error "delete timed out"})
            (:failed outcome)  (update summary :failed conj (:failed outcome))
            :else              (-> summary
                                   (update :deleted inc)
                                   (update :deleted-ids conj id))))
        {:requested (count ids) :deleted 0 :deleted-ids [] :failed []}
        (if delete-many
          (batch-deletes store delete-many ids)
          (per-id-deletes store ids)))))))
