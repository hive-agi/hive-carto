;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.vectordb.reuse
  "Vectors the :carto store already holds, by content hash, so code indexed
   under another scope (a new worktree, a second checkout) is not embedded
   again.

   The store is asked through the port every other read uses,
   `query-entries`, with :content-hashes: one row per hash it holds, carrying
   :content-hash and :embedding. Only a store that declares `capability` in
   its store-status is asked; another one would ignore the key and answer
   unrelated rows. The hashes given are the plain ones. A sealing decorator
   keys them itself, so sealed rows match under the writer's own key and no
   other.

   A lookup is an economy, never a condition: whatever goes wrong with it
   answers {}, and the caller embeds."
  (:require [hive-carto.cartography.vectordb-deadline :as deadline]
            [hive-carto.cartography.vectordb.base :as base]
            [hive-carto.runtime.ports :as ports]
            [hive-spi.embeddings.space :as space]
            [hive-spi.log.ports :as log]
            [hive-spi.memory.ports :as memory]
            [hive-spi.vector.host-services :as host]
            [malli.core :as m]))

(def capability
  "The store-status capability of a store that answers :content-hashes."
  :vectors-by-content-hash)

(def embed-type
  "The memory type carto snippets are embedded as."
  :carto-snippet)

(defn- capable? [status]
  (boolean (some #(= (name capability) (name %)) (:capabilities status))))

(defn- embedder
  "What the host says about the embedder snippets are routed to:
   {:dimension n-or-nil :space EmbeddingSpace-or-nil}. Naming the space may
   ask the provider for its digest, so it is done only when `space?`: the
   store recorded one to compare with."
  [space?]
  (let [route ((host/soft :routing/resolve-for-type (constantly nil)) embed-type)]
    {:dimension (:dimension route)
     :space     (when (and space? route)
                  ((host/soft :routing/space-for-resolved (constantly nil)) route))}))

(defn- same-model?
  "Do two spaces hold comparable vectors? The metric is left out: it says how
   an index scores a vector, not how the vector was made."
  [a b]
  (empty? (remove #{:metric} (space/differing-keys a b))))

(defn reusable-width
  "The width a stored vector must have to be reused, or nil when none may be.

   `status` is the store's status, `embedder` what the host says about the
   embedder in use. A store that records the space its vectors were made in
   (:embedding-space) must record the embedder's own: same provider, model,
   digest and dimension. A store that records none is judged by the width of
   its collection, which must be the embedder's when that is known. Two
   models of one width are then not told apart."
  [{:keys [embedding-space vector-size]} {:keys [space dimension]}]
  (let [dimension (or (:dimension space) dimension)]
    (cond
      (and embedding-space
           (not (and space (same-model? space embedding-space)))) nil
      (and dimension vector-size (not= dimension vector-size))    nil
      :else                                                       (or vector-size dimension))))

(defn- usable
  "{hash vector} of the `rows` that answer one of `hashes` with a vector of
   `width`. A zero vector is a placeholder, not an embedding."
  [rows hashes width]
  (let [wanted (set hashes)]
    (into {}
          (keep (fn [{:keys [content-hash embedding]}]
                  (when (and (contains? wanted content-hash)
                             (= width (count embedding))
                             (not-every? zero? embedding))
                    [content-hash embedding])))
          rows)))

(defn- ask
  "One lookup in `store` of the hashes of `hash->tags`. Throws when the store
   answers a failure map instead of rows."
  [store hash->tags]
  (let [hashes (vec (keys hash->tags))
        status (memory/store-status store)
        width  (when (capable? status)
                 (reusable-width status (embedder (some? (:embedding-space status)))))]
    (if-not width
      {}
      (let [rows (memory/query-entries store {:content-hashes hashes
                                              ;; the key a sealing store keeps a hash under
                                              :hash-tags      hash->tags
                                              :limit          (count hashes)
                                              ;; tags: a store that hides rows judges by them
                                              :output-fields  ["content-hash" "tags"]})]
        (when (map? rows)
          (throw (ex-info (str "the store answered "
                               (or (:error rows) (first (:errors rows)) "a failure"))
                          {:error :carto/lookup-failed :answer rows})))
        (usable rows hashes width)))))

(defn stored-vectors
  "{hash vector} for those hashes of `hash->tags` ({plain-hash tags of the
   entry about to be written}) the :carto store holds a reusable vector for,
   in one store call under the lookup deadline and a breaker of its own. {}
   when the store cannot answer, is too slow or fails: never a throw. A
   failure is logged once here, a missed deadline by the breaker it opens;
   while that is open nothing is asked and nothing logged."
  [hash->tags]
  (if (empty? hash->tags)
    {}
    (try
      (deadline/with-deadline :carto :stored-vectors :lookup
                              #(ask (base/carto-store) hash->tags)
                              (ports/port :memory/store))
      (catch InterruptedException e (throw e))
      (catch Exception e
        (when-not (= :carto/vector-store-unresponsive (:error (ex-data e)))
          (log/warn "carto: no stored vectors for" (count hash->tags)
                    "snippets, embedding them:" (ex-message e)))
        {}))))

(m/=> reusable-width
      [:=> [:cat [:maybe :map] [:maybe :map]] [:maybe pos-int?]])

(m/=> stored-vectors
      [:=> [:cat [:sequential :string]]
       [:map-of :string [:sequential number?]]])
