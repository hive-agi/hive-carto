(ns hive-carto.carto-editing.snippet-cache
  "Budgeted, cached access to carto snippet queries and hash-store lookups."
  (:require [clojure.edn :as edn]
            [hive-spi.log.ports :as log]
            [hive-carto.carto-editing.errors :as cerr]
            [hive-carto.carto-editing.config :as cfg]
            [hive-carto.carto-editing.bridges
             :refer [query-memory file-path->ns-name file-content-hash extract-tag]]
            [hive-dsl.gate :as gate]
            [hive-dsl.bounded-atom :as ba]
            [hive-weave.safe :as ws]
            [hive-dsl.result :refer [rescue]]))

(defonce ^:private snippet-cache
  ;; {[file-path project-id] -> <vec of snippet maps, each carrying full :content>}.
  ;; Values are pure data, so eviction is safe (not the resource trap). bget
  ;; TTL-expires on read; LRU + :max-entries caps content-bearing entries so
  ;; read-only files can no longer accumulate one entry per key for JVM lifetime.
  (doto (ba/bounded-atom {:max-entries 256
                          :ttl-ms (cfg/snippet-cache-ttl-ms)
                          :eviction-policy :lru
                          :name "snippet-cache"})
    (ba/register-sweepable! :carto-editing/snippet-cache)))

(defonce ^:private hash-store-cache
  ;; {project-id -> {file-path -> content-hash}}. Same bounded discipline.
  (doto (ba/bounded-atom {:max-entries 256
                          :ttl-ms (cfg/snippet-cache-ttl-ms)
                          :eviction-policy :lru
                          :name "hash-store-cache"})
    (ba/register-sweepable! :carto-editing/hash-store-cache)))

(defonce ^:private snippet-warming (atom #{}))

(defonce ^:private snippet-query-gate
  (gate/gate {:name :snippet-query :permits 1 :timeout-ms 5000}))

(defonce ^:private hash-store-gate
  (gate/gate {:name :hash-store :permits 1 :timeout-ms 5000}))

(defn invalidate-snippet-cache!
  "Remove a cached entry (or the whole cache when no key). Called by the write
   path after carto-propagate has emitted its events so the next read sees fresh
   data. Also drops the per-project hash-store cache so freshness re-checks."
  ([] (ba/bclear! snippet-cache)
      (ba/bclear! hash-store-cache))
  ([file-path project-id]
   (ba/bounded-swap! snippet-cache dissoc [file-path project-id])
   (ba/bounded-swap! hash-store-cache dissoc project-id)))

(defn fetch-snippets-and-cache!
  "Run the actual vectordb query, populate the cache, clear the warming flag,
   and record a :carto/* Result in errors/last-results for status surfacing.

   `ns-name` nil selects the `file:<file-path>` tag instead of `ns:<ns-name>`:
   every indexed row carries a file: tag, so a file whose path yields no
   namespace (outside the derivable source roots) still resolves.

   Serialized through `snippet-query-gate` — after acquiring the permit the
   cache is re-checked so a prior holder's result short-circuits subsequent
   callers. Synchronous — call from a future if you don't want to block."
  [file-path project-id ns-name]
  (try
    (gate/with-gate snippet-query-gate
      (let [cache-key [file-path project-id]
            cached    (ba/bget snippet-cache cache-key)]
        (if cached
          cached
          (let [tags     (if ns-name
                           ["carto" (str "ns:" ns-name)]
                           ["carto" (str "file:" file-path)])
                snippets (vec (query-memory tags project-id))]
            (ba/bput! snippet-cache cache-key snippets)
            (if (empty? snippets)
              (cerr/record-result! :snippet-query
                                   (cerr/carto-err :carto/no-carto
                                                   {:file file-path :project-id project-id}))
              (cerr/record-result! :snippet-query
                                   (cerr/carto-ok {:file file-path
                                                   :count (count snippets)})))
            snippets))))
    (catch Exception e
      (log/debug "carto snippet fetch failed for" file-path ":" (ex-message e))
      (cerr/record-result! :snippet-query
                           (cerr/carto-err :carto/query-failed
                                           {:file file-path
                                            :project-id project-id
                                            :message (ex-message e)}))
      [])
    (finally
      (swap! snippet-warming disj [file-path project-id]))))

(defn find-carto-snippets-for-file
  "Find all carto snippets for a file path on the vectordb: by its ns: tag when
   the path derives a namespace, otherwise by its file:<abs> tag — the
   provenance every indexed row carries, so a file outside the derivable source
   roots still resolves. Non-string `file-path` yields [].

   Budgeted: when the cache is cold, the query runs with a hard
   snippet-query-budget-ms timeout. On timeout, returns [] and kicks a
   background pre-warm future so the next read within snippet-cache-ttl-ms
   sees warm data. This keeps the event thread responsive even when the
   underlying Milvus tag filter takes tens of seconds."
  [file-path project-id]
  (if-not (string? file-path)
    []
    (let [ns-name   (file-path->ns-name file-path)
          cache-key [file-path project-id]
          cached    (ba/bget snippet-cache cache-key)]
      (cond
        ;; Warm cache hit — instant. bget TTL-expires stale entries on read.
        cached
        cached

        ;; Cold — try the query under a tight budget.
        :else
        (let [fut (future (fetch-snippets-and-cache! file-path project-id ns-name))
              result (ws/deref-safe fut (cfg/snippet-query-budget-ms) ::warming)]
          (if (= result ::warming)
            (let [err (cerr/carto-err :carto/budget-exhausted
                                      {:file file-path
                                       :project-id project-id
                                       :budget-ms (cfg/snippet-query-budget-ms)
                                       :stage :snippet-query})]
              (swap! snippet-warming conj cache-key)
              (cerr/record-result! :snippet-query err)
              (log/debug "carto snippet query over budget for" file-path
                         "— background warm-up dispatched")
              (cerr/attach-result [] err))
            result))))))

(defn fetch-hash-store-and-cache!
  "Run the actual hash-store query, populate the cache, and record a :carto/*
   Result in errors/last-results for status surfacing. Serialized through
   `hash-store-gate` — after acquiring the permit the cache is re-checked so a
   prior holder's result short-circuits subsequent callers. Synchronous."
  [project-id]
  (try
    (gate/with-gate hash-store-gate
      (let [cached (ba/bget hash-store-cache project-id)]
        (if cached
          cached
          (let [stored   (first (query-memory ["carto" "hashes"] project-id :limit 1))
                hash-map (when stored
                           (rescue nil
                             (edn/read-string (:content stored))))
                hashes   (or hash-map {})]
            (ba/bput! hash-store-cache project-id hashes)
            (cerr/record-result! :hash-store
                                 (cerr/carto-ok {:project-id project-id
                                                 :count (count hashes)}))
            hashes))))
    (catch Exception e
      (log/debug "carto hash-store fetch failed for" project-id ":" (ex-message e))
      (cerr/record-result! :hash-store
                           (cerr/carto-err :carto/query-failed
                                           {:project-id project-id
                                            :stage :hash-store
                                            :message (ex-message e)}))
      {})))

(defn load-hash-store
  "Fetch the {file-path -> content-hash} map for a project, TTL-cached and
   budgeted. Cold call runs under snippet-query-budget-ms; on timeout returns
   an empty map and kicks a background warm-up so the next call is fast."
  [project-id]
  (let [cached (ba/bget hash-store-cache project-id)]
    (cond
      cached
      cached

      :else
      (let [fut (future (fetch-hash-store-and-cache! project-id))
            result (ws/deref-safe fut (cfg/snippet-query-budget-ms) ::warming)]
        (if (= result ::warming)
          (let [err (cerr/carto-err :carto/budget-exhausted
                                    {:project-id project-id
                                     :budget-ms (cfg/snippet-query-budget-ms)
                                     :stage :hash-store})]
            (cerr/record-result! :hash-store err)
            (log/debug "carto hash-store query over budget for" project-id
                       "— background warm-up dispatched")
            (cerr/attach-result {} err))
          result)))))

(defn check-freshness
  "Compare stored carto snippets against actual file on disk.
   Returns :fresh, :stale, or :no-carto."
  [file-path snippets]
  (if (empty? snippets)
    :no-carto
    (let [disk-hash (file-content-hash file-path)]
      (if (nil? disk-hash)
        :stale  ;; file unreadable = treat as stale
        (let [project-id (some #(extract-tag "scope:" (:tags %)) snippets)
              stored-hash (when project-id (get (load-hash-store project-id) file-path))]
          (if (and stored-hash (= stored-hash disk-hash))
            :fresh
            :stale))))))

(defn snippets->outline
  "Build a concise outline from carto snippets for injection into coeffects.
   Returns map of {qualified-name -> {:type str :visibility str :content str}}."
  [snippets]
  (into {}
        (keep (fn [snippet]
                (let [tags    (or (:tags snippet) [])
                      qn      (extract-tag "qn:" tags)
                      form-ty (extract-tag "form:" tags)
                      vis     (extract-tag "vis:" tags)]
                  (when qn
                    [qn {:type       (or form-ty "def")
                         :visibility (or vis "public")
                         :content    (:content snippet)}]))))
        snippets))
