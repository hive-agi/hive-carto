;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.artisan.carto.read.scope-catalog
  "The {id -> {:qn :scope}} naming map of a scope, cached.

   callees, cut-edges and read-file each scrolled 20000 carto rows (in
   cut-edges and read-file :full, from EVERY scope) to name the ids their
   edges point at, on every call. The rows they used are a qn tag and a
   project-id. This namespace reads exactly those two fields, every row of
   the scope page by page (`:limit :all`, so a scope past 20000 rows is no
   longer silently cut), and keeps the map in `read-model`, which drops it
   when the scope is written and after its TTL.

   `query` is injected (the 2-arity defaults to `resolve/query-memory`) so a
   recording stub shows what was read, and how often."
  (:require [hive-carto.artisan.carto.read.resolve :as resolve]
            [hive-carto.cartography.read-model :as read-model]))

(def fields
  "The payload a naming map needs. \"id\" is asked for explicitly: the map is
   KEYED by it, and a store that answers a projection without it would key
   every row under nil."
  ["id" "tags" "project-id"])

(defn id->info
  "Pure: {id -> {:qn :scope}} for the `rows` that carry a qn tag; a row with
   no project-id is named under `default-scope`."
  [rows default-scope]
  (into {}
        (keep (fn [e]
                (when-let [qn (resolve/extract-tag "qn:" (:tags e))]
                  [(:id e) {:qn qn :scope (or (:project-id e) default-scope)}])))
        rows))

(defn- load-rows
  [query scopes]
  (query ["carto"] nil :project-ids (vec scopes) :limit :all :output-fields fields))

(defn scope-info
  "{id -> {:qn :scope}} over every carto row of `scopes` (scope spellings),
   from the cache while the scope is unwritten. nil when the store did not
   answer (never cached)."
  ([scopes] (scope-info resolve/query-memory scopes))
  ([query scopes]
   (when (seq scopes)
     (let [{:keys [entries unanswered?]}
           (read-model/entries (vec scopes) :all
                               #(load-rows query scopes)
                               [::id->info query])]
       (when-not unanswered?
         (id->info entries (first scopes)))))))

(defn scope-id->qn
  "{id -> qn} of `scope-info`."
  ([scopes] (scope-id->qn resolve/query-memory scopes))
  ([query scopes]
   (into {} (map (fn [[id {:keys [qn]}]] [id qn])) (scope-info query scopes))))

(defn ids->qn
  "{id -> qn} for exactly `ids`, read by id in batches of `batch` (no scope
   scroll): the endpoints of a known edge set may live in any scope.
   `get-entries` answers nil when the store cannot batch-read; then so does
   this, so the caller can tell 'no names' from 'could not ask'."
  ([ids] (ids->qn resolve/get-entries ids 1000))
  ([get-entries ids batch]
   (reduce (fn [acc chunk]
             (if-let [es (get-entries (vec chunk))]
               (into acc (keep (fn [e]
                                 (when-let [qn (resolve/extract-tag "qn:" (:tags e))]
                                   [(:id e) qn])))
                     es)
               (reduced nil)))
           {}
           (partition-all batch (sort (distinct (remove nil? ids)))))))
