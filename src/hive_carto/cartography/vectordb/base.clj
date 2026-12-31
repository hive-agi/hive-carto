;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.vectordb.base
  "Bottom stratum of the :carto vector-store facade: which store answers the
   :carto slot, and telling the read model that a write happened.

   The read, write, delete and embedding namespaces build on this one and
   never on each other; `vectordb-facade` re-exports them all."
  (:require [hive-carto.cartography.read-model :as read-model]
            [hive-carto.runtime.ports :as ports]))

(defn carto-store
  "Resolve the :carto store through the injected host port."
  []
  (or (ports/invoke-or :memory/store nil :carto)
      (throw (ex-info "No memory store registered for the :carto slot"
                      {:error :carto/store-unavailable
                       :slot :carto}))))

(defn available?
  "Check if a :carto memory store backend is registered and ready."
  []
  (some? (ports/invoke-or :memory/store nil :carto)))

(defn- entry-files
  "The `file:` paths of `entry`'s tags."
  [entry]
  (into [] (keep (fn [t] (when (and (string? t) (.startsWith ^String t "file:"))
                           (subs t 5))))
        (:tags entry)))

(defn written-scopes
  "{pid files-or-nil} for the entries a write touches. Pure. A pid maps to
   the files its entries name when EVERY entry of that pid names one, so the
   read model invalidates only those files; otherwise to nil, which
   invalidates the whole scope."
  [entries]
  (reduce (fn [m [pid es]]
            (let [fss (map entry-files es)]
              (assoc m pid (when (every? seq fss) (vec (distinct (apply concat fss)))))))
          {}
          (group-by :project-id (filter :project-id entries))))

(defn noting-write
  "Run `thunk`, then tell the read model its scopes changed, whether the write
   succeeded or threw (a failed write may still have landed partly).
   Entries that name their files invalidate only those files of their scope
   (`written-scopes`); `project-ids` empty means the scope is unknown: every
   catalog is dropped."
  [project-ids thunk]
  (try
    (thunk)
    (finally
      (let [scopes (written-scopes project-ids)]
        (if (seq scopes)
          (run! (fn [[pid files]] (read-model/note-write! pid files)) scopes)
          (read-model/note-write! nil))))))
