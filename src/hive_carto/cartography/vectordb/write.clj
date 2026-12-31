;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.vectordb.write
  "Writes to the :carto store: index (single and batch) and update. Every
   write stores `file:` tags relative to the project root (`path-anchor`)
   and tells the read model its scope changed (`base/noting-write`)."
  (:require [hive-spi.memory.ports :as memory]
            [hive-weave.parallel :as wp]
            [hive-spi.log.ports :as log]
            [hive-dsl.result :refer [rescue]]
            [hive-carto.cartography.path-anchor :as anchor]
            [hive-carto.cartography.vectordb.base :as base]
            [hive-carto.cartography.vectordb.embedding :as embedding]))

(def vector-counts
  "Metadata key of an `index-memory-entries!` answer: where the batch's
   vectors came from, {:embedded n :reused n :failed n}
   (`embedding/attach-embeddings`). `scan.dedupe` reads it by this name."
  :hive-carto/vector-counts)

(defn- embeddable
  "`entries` with their embeddings (`embedding/attach-embeddings`):
   {:pairs [[index entry] ...] :counts {...}}, the pairs without the entries
   the embedder failed on. Those are logged once, with the reason, and stay
   out of the index: their id answers nil, which the scan counts as dropped
   and writes again next time."
  [entries]
  (let [{:keys [entries unembedded counts error]} (embedding/attach-embeddings entries)]
    (when (seq unembedded)
      (log/warn "carto:" (count unembedded) "of" (count entries)
                "snippets not indexed, no embedding:" error))
    {:pairs  (into [] (comp (map-indexed vector) (remove (comp unembedded first))) entries)
     :counts counts}))

(defn index-memory-entry!
  "Index a carto snippet via the :carto backend. Returns entry ID, or nil when
   its embedding failed. The entry's `file:` tags are stored relative to its
   project root (`path-anchor`). Content embedded before is not embedded
   again (`embedding/attach-embeddings`)."
  [entry]
  (base/noting-write [entry]
                     #(when-let [[_ e] (first (:pairs (embeddable [(anchor/encode-entry entry)])))]
                        (memory/add-entry! (base/carto-store) e))))

(defn index-memory-entries!
  "Batch-index multiple carto snippets via the :carto backend.

   Two-stage for throughput (see kanban [CARTO-EMBED-THROUGHPUT]):
     1. give every entry of the batch its vector, a stored one when the store
        holds one, else through the bulk port (`embeddable`);
     2. upsert concurrently via hive-weave bounded-pmap (never bare pmap).
   With :embedding pre-attached, add-entry!'s resolve-vector skips re-embedding
   and just upserts — so the concurrent stage is I/O (Qdrant), not GPU, bound.
   An entry whose embedding failed is not upserted, and never embedded alone
   in stage 2; a failed/timed-out upsert yields nil.

   `file:` tags are stored relative to each entry's project root
   (`path-anchor/encode-entry`).

   Returns a vector of entry IDs (one per input entry, positionally matched;
   nil where an individual entry failed), with the batch's `vector-counts`
   as metadata."
  [entries]
  (let [store   (base/carto-store)
        enc     (anchor/memo-anchor anchor/*anchor*)
        entries (mapv #(anchor/encode-entry enc %) entries)]
    (if (empty? entries)
      []
      (base/noting-write
       entries
       #(let [{:keys [pairs counts]} (embeddable entries)
              ids (wp/bounded-pmap
                   {:concurrency 12 :timeout-ms 30000 :fallback nil}
                   ;; hive-weave's pool does not convey bindings: carry the
                   ;; caller's (a KG pass's scope-roots flags) to the upsert.
                   (bound-fn [[_ entry]]
                     (try
                       (memory/add-entry! store entry)
                       (catch Exception e
                         (log/warn "carto index-memory-entries!: entry failed:"
                                   (:id entry) (ex-message e))
                         nil)))
                   pairs)]
          (with-meta (mapv (zipmap (map first pairs) ids) (range (count entries)))
            {vector-counts counts}))))))

(defn- encode-updates
  "`updates` with its `:tags` encoded for storage. The project root is read
   from `updates` or, failing that, from the stored entry."
  [id updates]
  (if (some anchor/file-tag? (:tags updates))
    (let [pid (or (:project-id updates)
                  (:project-id (rescue nil (memory/get-entry (base/carto-store) id))))]
      (assoc updates :tags (:tags (anchor/encode-entry anchor/*anchor*
                                                       {:project-id pid
                                                        :tags (:tags updates)}))))
    updates))

(defn update-entry!
  "Update an existing carto snippet's attributes via the :carto backend.
   `file:` tags in `updates` are stored relative, like on index."
  [id updates]
  (base/noting-write nil #(memory/update-entry! (base/carto-store) id (encode-updates id updates))))

(defn update-metadata!
  "Merge `updates` onto carto snippet `id` WITHOUT re-running the embedder,
   when the :carto store implements `IMemoryStoreMetadataWrite`; otherwise
   through `update-entry!`, which re-embeds. `updates` must not carry
   :content or :type. Returns {:mode :metadata|:reembed :entry <result>}."
  [id updates]
  (let [store   (base/carto-store)
        updates (encode-updates id updates)]
    (base/noting-write
     nil
     #(if (satisfies? memory/IMemoryStoreMetadataWrite store)
        {:mode :metadata :entry (memory/update-metadata! store id updates)}
        {:mode :reembed  :entry (memory/update-entry! store id updates)}))))

(defn cleanup-expired!
  "Delete expired carto snippets via the :carto backend."
  []
  (base/noting-write nil #(memory/cleanup-expired! (base/carto-store))))
