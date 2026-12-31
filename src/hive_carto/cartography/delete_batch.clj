;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.delete-batch
  "Delete a set of snippet ids in as few store round trips as the store
   allows.

   The scan, reap and reconcile paths used to delete one id per call, so a
   sweep of N rows cost N sequential round trips. They now collect the ids
   first and hand them here once. `delete-all!` takes the same injected
   store map those paths already carry: with `:delete-many!` (the facade's
   `delete-entries!`, which uses the store's batch delete port when it has
   one and bounded concurrent per-id deletes when it does not) every id goes
   in ONE call; without it, one `:delete!` per id, as before.")

(def ^:private nothing-deleted {:deleted-ids [] :failed []})

(defn- per-id
  "One `delete!` per id. A throw is recorded against its id and the rest
   still run."
  [delete! ids]
  (reduce (fn [acc id]
            (try
              (delete! id)
              (update acc :deleted-ids conj id)
              (catch Exception e
                (update acc :failed conj {:id id :error (ex-message e)}))))
          nothing-deleted
          ids))

(defn delete-all!
  "Delete every id of `ids` (duplicates and nils dropped) through `store`,
   {:delete! (fn [id]) :delete-many! (fn [ids] -> {:deleted-ids :failed})},
   either key optional. Returns {:deleted-ids [id ...] :failed [{:id ..} ...]}.

   With `:delete-many!` the ids go in one call and its own outcome is
   returned; a throw from it is recorded against every id. Otherwise
   `:delete!` runs once per id and a throw is recorded against that id.
   No ids, or neither key: nothing is deleted."
  [{:keys [delete! delete-many!]} ids]
  (let [ids (into [] (comp (remove nil?) (distinct)) ids)]
    (cond
      (empty? ids)  nothing-deleted
      delete-many!  (try
                      (let [r (delete-many! ids)]
                        {:deleted-ids (vec (:deleted-ids r))
                         :failed      (vec (:failed r))})
                      (catch Exception e
                        {:deleted-ids []
                         :failed      (mapv (fn [id] {:id id :error (ex-message e)}) ids)}))
      delete!       (per-id delete! ids)
      :else         nothing-deleted)))
