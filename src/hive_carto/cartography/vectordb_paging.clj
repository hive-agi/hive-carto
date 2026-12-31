;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.vectordb-paging
  "Paged and counted reads against a :carto store, for `vectordb-facade`.

   carto-snippets holds millions of points, and one scroll of 10k rows cost
   2.08 s and 8.9 MB (2026-10-21). Callers asked for 20k, 100k and 500k rows
   in ONE call, every tag variant under ONE 15 s read deadline, and missed
   it: 'carto vector store did not answer :query-entries within 15000 ms' was
   the size of the request, not a dead store. And a caller that wanted a
   NUMBER read up to 10k rows to count them.

   Here a read walks the store's own cursor (hive-spi `IMemoryStorePage`),
   one page per round trip and one deadline per page, and a count asks the
   store's exact count (`IMemoryStoreCount`). Both ports are optional and
   newer than some hive-spi builds, so they are resolved by name at call
   time. A store without them is read as before, one `query-entries` per tag
   variant, each under a deadline of its own.

   The store, the deadline wrapper (`read!`, (fn [op thunk])) and the
   options are passed in, so a recording stub proves what was sent."
  (:require [clojure.string :as str]
            [hive-spi.memory.ports :as memory]))

(def page-size
  "Rows per round trip. A 10k-row scroll measured 2.08 s; 1000 rows keep a
   page two orders of magnitude inside the read deadline, payload included."
  1000)

(def ^:dynamic *page-size*
  "The live page size. Dynamic so a test can walk a small fixture in several
   pages."
  page-size)

(defn- port
  "The var `sym` of hive-spi.memory.ports, deref'd, or nil when this hive-spi
   does not have it."
  [sym]
  (some-> (ns-resolve 'hive-spi.memory.ports sym) deref))

(defn- implements?
  [store proto-sym]
  (boolean (when-let [p (port proto-sym)] (satisfies? p store))))

(defn page-fn
  "(fn [store opts] -> {:rows :next-cursor}) when `store` implements the page
   port, else nil."
  [store]
  (when (implements? store 'IMemoryStorePage)
    (port 'query-page)))

(defn count-fn
  "(fn [store opts] -> long) when `store` implements the count port, else
   nil."
  [store]
  (when (implements? store 'IMemoryStoreCount)
    (port 'count-entries)))

(defn batch-delete-fn
  "(fn [store ids] -> [delete-entry! result per id]) when `store` implements
   the batch delete port (hive-spi IMemoryStoreBatchDelete), else nil."
  [store]
  (when (implements? store 'IMemoryStoreBatchDelete)
    (port 'delete-entries!)))

(defn unbounded?
  "True when `limit` asks for every matching row: :all."
  [limit]
  (= :all limit))

(defn projection
  "`output-fields` as the store's projection (strings), or nil for the
   store's default payload. :id always survives a projection."
  [output-fields]
  (when (seq output-fields)
    (vec (distinct (map #(if (keyword? %) (name %) (str/trim (str %))) output-fields)))))

(defn walk
  "Every row `page` answers for `opts`, at most `limit` (:all for every
   row), page by page.

   `page` is (fn [opts] -> {:rows :next-cursor}), already wrapped in the
   per-page deadline. No request asks for more than *page-size* rows, nor for
   more than the rows still wanted. A short page with a cursor is NOT the
   end: the walk follows the cursor until it is nil (IMemoryStorePage)."
  [page opts limit]
  (let [size (max 1 (long *page-size*))]
    (loop [cursor nil, acc (transient [])]
      (let [wanted (if (unbounded? limit) size (min size (- (long limit) (count acc))))]
        (if-not (pos? wanted)
          (persistent! acc)
          (let [{:keys [rows next-cursor]} (page (assoc opts :limit wanted :cursor cursor))
                acc (reduce conj! acc rows)]
            (if (some? next-cursor)
              (recur next-cursor acc)
              (persistent! acc))))))))

(defn read-rows
  "The rows of `store` matching `base` (query-entries filter opts) under any
   of the tag vectors `variants`, distinct, at most `limit` (:all for every
   row).

   With the page port each variant is walked page by page; without it each
   variant is ONE query-entries (with :limit Integer/MAX_VALUE for :all, the
   only way to ask such a store for everything). Either way every round trip
   runs through `read!` on its own, so the deadline bounds one page or one
   variant, never the sum of them."
  [store read! base variants limit]
  (let [pf   (page-fn store)
        one  (fn [tags]
               (let [opts (assoc base :tags tags)]
                 (if pf
                   (walk (fn [o] (read! :query-entries #(pf store o))) opts limit)
                   (read! :query-entries
                          #(memory/query-entries
                            store (assoc opts :limit (if (unbounded? limit) Integer/MAX_VALUE limit)))))))]
    (if (= 1 (count variants))
      (vec (one (first variants)))
      (into [] (cond-> (comp (mapcat one) (distinct))
                 (not (unbounded? limit)) (comp (take limit)))
            variants))))

(defn count-rows
  "How many rows of `store` match `base` under any of the tag vectors
   `variants`. One variant on a store with the count port is the store's own
   exact count: no row is read. Two variants can match the same row, and a
   store without the port has no count to ask, so those count the distinct
   ids of an id-only walk. Throws when the store cannot answer; never 0 for a
   failure."
  [store read! base variants]
  (if-let [cf (when (= 1 (count variants)) (count-fn store))]
    (long (read! :count-entries #(cf store (assoc base :tags (first variants)))))
    (->> (read-rows store read! (assoc base :output-fields ["id"]) variants :all)
         (into #{} (keep :id))
         count
         long)))
