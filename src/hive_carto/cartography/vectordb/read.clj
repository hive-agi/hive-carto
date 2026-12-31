;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.vectordb.read
  "Reads from the :carto store: get, query, count, raw query, duplicate
   lookup and semantic search. Every read runs under a deadline and behind
   the :carto circuit breaker (`vectordb-deadline`, which owns the
   *read-deadline-ms* / *search-deadline-ms* vars), and answers `file:` tags
   absolute (`path-anchor`)."
  (:require [hive-carto.runtime.ports :as ports]
            [hive-spi.memory.decorate :as decorate]
            [hive-spi.memory.ports :as memory]
            [hive-carto.cartography.path-anchor :as anchor]
            [hive-carto.cartography.vectordb-deadline :as deadline]
            [hive-carto.cartography.vectordb-paging :as paging]
            [hive-carto.cartography.vectordb.base :as base]))

(defn- with-deadline
  "Run `thunk`, a :carto read, under the deadline for `kind` (:read or
   :search) and behind the :carto slot's circuit breaker. Throws
   :carto/vector-store-unresponsive on expiry and, without calling the store,
   while the breaker is open. See `vectordb-deadline/with-deadline`.

   The installed :memory/store port names the store the breaker judges, so
   installing a different one (a reload, a test's own store) starts the
   :carto circuits over instead of inheriting an open one."
  [op kind thunk]
  (deadline/with-deadline :carto op kind thunk (ports/port :memory/store)))

(defn get-entry-by-id
  "Get a carto snippet by ID from the :carto backend, `file:` tags absolute.
   Throws :carto/vector-store-unresponsive when the store misses its deadline."
  [id]
  (anchor/decode-entry anchor/*anchor* nil
                       (with-deadline :get-entry-by-id :read
                         #(memory/get-entry (base/carto-store) id))))

(defn get-entries-by-ids
  "Get carto snippets by ID from the :carto backend in one round-trip when the
   store implements IMemoryStoreBatch, else one get-entry per id. Returns a
   seq of entries; missing ids are omitted and order is not guaranteed, so
   callers index by :id. `file:` tags come back absolute.

   The whole batch runs under one read deadline."
  [ids]
  (let [store (base/carto-store)
        ids   (vec (distinct (remove nil? ids)))
        dec   (anchor/memo-anchor anchor/*anchor*)]
    (anchor/decode-result
     dec nil
     (if (empty? ids)
       []
       (with-deadline :get-entries-by-ids :read
         #(if (satisfies? memory/IMemoryStoreBatch store)
            (memory/get-entries store ids)
            (into [] (keep (fn [id] (memory/get-entry store id))) ids)))))))

(defn query-entries
  "Query carto snippets with filtering.
   Accepts keyword args for backward compat with chroma API.
   Pass :include-content? true to opt in to the :content payload field —
   default omits it so catchup metadata reads stay cheap.

   PATHS. Rows come back with ABSOLUTE `file:` tags resolved against this
   host's project root; a row whose stored path names no file here carries
   `path-anchor/unanchored-tag`. A `file:<abs>` filter also matches rows stored
   with the relative spelling, so pre- and post-codec rows both answer.

   SIZE. `:limit :all` reads every matching row. `:output-fields` (entry-key
   names) projects the payload to those fields: read only what you use. A
   store with the hive-spi page port is walked one page per round trip
   (`vectordb-paging`), so no request carries more than a page; every page,
   and every tag variant of a store without that port, runs under its OWN
   read deadline.

   Throws :carto/vector-store-unresponsive when the store misses a deadline."
  [& {:keys [project-id project-ids tags limit output-fields] :or {limit 100} :as opts}]
  (let [store (base/carto-store)
        dec   (anchor/memo-anchor anchor/*anchor*)
        pid   (or project-id (when (= 1 (count project-ids)) (first project-ids)))
        base  (cond-> (merge {:include-expired? false :include-content? false}
                             (select-keys opts [:type :project-id :project-ids :exclude-tags
                                                :include-expired? :include-content?]))
                (seq output-fields) (assoc :output-fields (paging/projection output-fields)))
        rows  (paging/read-rows store #(with-deadline %1 :read %2) base
                                (anchor/query-tag-variants (when pid (anchor/-root dec pid)) tags)
                                limit)]
    (anchor/decode-result dec pid rows)))

(defn count-entries
  "How many carto snippets match the filter (:type :project-id :project-ids
   :tags :exclude-tags :include-expired?), as a long, WITHOUT reading their
   rows when the store can count (Qdrant count). See
   `vectordb-paging/count-rows`. Throws when the store cannot answer; a
   failed count is never 0."
  [& {:keys [project-id project-ids tags] :as opts}]
  (let [dec (anchor/memo-anchor anchor/*anchor*)
        pid (or project-id (when (= 1 (count project-ids)) (first project-ids)))]
    (paging/count-rows (base/carto-store) #(with-deadline %1 :read %2)
                       (select-keys opts [:type :project-id :project-ids :exclude-tags :include-expired?])
                       (anchor/query-tag-variants (when pid (anchor/-root dec pid)) tags))))

(defn- distinct-values-fn
  "The backend's `distinct-values` var when the :carto store declares the
   :distinct-values capability and its implementation is loaded, else nil."
  [store]
  (when (some #(= "distinct-values" (name %))
              (:capabilities (memory/store-status store)))
    (some-> (try (requiring-resolve 'hive-qdrant.store/distinct-values)
                 (catch Throwable _ nil))
            deref)))

(defn distinct-values-capable?
  "True when the :carto store can answer `distinct-values`. False, never a
   throw, when no store is registered or it lacks the capability."
  []
  (boolean (try (distinct-values-fn (base/carto-store))
                (catch Throwable _ nil))))

(defn distinct-values
  "Every distinct value of payload FIELD among the :carto points matching the
   filter (:type :project-id :project-ids :exclude-tags, and :limit, default
   100000), as [{:value v :count n}], exactly: the backend throws rather than
   answer a truncated list. Read off the BACKEND store (decorators peeled),
   whose payload fields are what qdrant indexes, under the read deadline and
   the :carto breaker.

   Throws :carto/capability-absent when the store cannot answer (see
   `distinct-values-capable?`), and :carto/vector-store-unresponsive on a
   missed deadline."
  [field & {:as opts}]
  (let [store (base/carto-store)
        f     (or (distinct-values-fn store)
                  (throw (ex-info "the :carto store has no :distinct-values capability"
                                  {:error :carto/capability-absent
                                   :capability :distinct-values})))]
    (with-deadline :distinct-values :read
      #(f (decorate/base-store store) field (or opts {})))))

(defn query-raw-entries
  "Carto snippets of `project-id` AS STORED: no path decoding. For the path
   migration only, which must see what is actually on disk in the store.
   Throws :carto/vector-store-unresponsive when the store misses its deadline."
  [project-id limit]
  (with-deadline :query-raw-entries :read
    #(memory/query-entries (base/carto-store)
                           {:project-id project-id
                            :tags       ["carto"]
                            :limit      limit})))

(defn find-duplicate
  "Find carto snippet with matching content-hash in the given type.
   Accepts keyword args for backward compat with chroma API.
   Throws :carto/vector-store-unresponsive when the store misses its deadline:
   a silent nil here would report 'no duplicate' and mint a second copy."
  [type content-hash & {:keys [project-id]}]
  (with-deadline :find-duplicate :read
    #(memory/find-duplicate (base/carto-store) type content-hash
                            {:project-id project-id})))

(defn search-similar
  "Semantic similarity search over carto snippets via the :carto backend.
   Accepts keyword args for backward compat with chroma API. Rows come back
   with absolute `file:` tags, as `query-entries` answers them.
   `:embedding`, when given, is the query's vector: the store searches with
   it instead of embedding `query-text` (a caller searching several scopes
   embeds once). Runs under the SEARCH deadline, the wider one: without an
   `:embedding` this path embeds the query before it queries."
  [query-text & {:keys [limit type project-ids exclude-tags embedding]
                 :or {limit 10}}]
  (anchor/decode-result
   (anchor/memo-anchor anchor/*anchor*)
   (when (= 1 (count project-ids)) (first project-ids))
   (with-deadline :search-similar :search
     #(memory/search-similar (base/carto-store) query-text
                             (cond-> {:limit        limit
                                      :type         type
                                      :project-ids  project-ids
                                      :exclude-tags exclude-tags}
                               (seq embedding) (assoc :embedding embedding))))))
