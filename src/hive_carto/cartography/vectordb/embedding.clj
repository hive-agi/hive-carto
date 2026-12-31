;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.vectordb.embedding
  "Embedding for carto snippets: what text an entry embeds as, and attaching
   embeddings to a batch of entries in one provider call over `embed-cache`.
   Also the host's optional embedding-provider capabilities."
  (:require [clojure.string :as str]
            [hive-carto.runtime.ports :as ports]
            [hive-carto.cartography.embed-cache :as embed-cache]
            [malli.core :as m]
            [hive-carto.cartography.vectordb.ids :as ids]
            [hive-carto.cartography.vectordb.reuse :as reuse]))

(defn- ->embed-text
  "Text to embed for an entry's content. Mirrors hive-qdrant.store/->embed-text
   so the batch path embeds exactly what the single path would."
  [content]
  (cond
    (nil? content)    nil
    (string? content) (when-not (str/blank? content) content)
    :else             (pr-str content)))

(defn- embed-bulk
  "`texts` through the host's bulk port, on the :carto-snippet route
   (qwen3-embedding:4b, 2560d), the one the store's own embedder takes. nil
   when the host has no such port or routes no embedder."
  [texts]
  (ports/invoke-or :embedding/embed-batch nil :carto-snippet texts))

(defn- embed-key
  "[content-hash text tags] of `entry`: the hash its vector is looked up and
   stored under, the text it embeds as, and its tags; nil when it has nothing
   to embed."
  [{:keys [content content-hash tags]}]
  (when-let [text (->embed-text content)]
    [(if (str/blank? content-hash) (ids/content-hash content) content-hash) text tags]))

(defn- held-vectors
  "{hash vector} for the `asked` triples [hash text tags] that need no
   embedder: held by `embed-cache`, else by the store, asked once for all the
   others. The tags go along because they select the key a sealing store
   keeps the hash under; of entries with one hash the first one's count."
  [asked]
  (let [cached (into {} (keep (fn [[h text]] (when-let [v (embed-cache/cached text)] [h v]))) asked)
        others (reduce (fn [m [h _ tags]]
                         (if (or (cached h) (contains? m h)) m (assoc m h (vec tags))))
                       {} asked)]
    (merge (reuse/stored-vectors others) cached)))

(defn attach-embeddings
  "Attach :embedding to each of `entries` that gets a vector:
   {:entries [...] :unembedded #{index} :counts {...} :error message?},
   entries in order, each with its :content-hash. A vector comes from
   `embed-cache`, else from the store (`reuse/stored-vectors`, one call for
   the whole batch), and only for what neither holds from the embedder, in a
   few bulk calls. Entries of one content-hash share one vector, so equal
   content is embedded once.

   :counts says where the vectors came from: :embedded the ones the embedder
   made, :reused the entries that got one without it, :failed the entries it
   failed on.

   An embedder that FAILS leaves what it did not embed in :unembedded, with
   the reason in :error. The caller must not hand those to the store: the
   store would embed each one alone, so a chunk that found the embedder
   overloaded came back as one call per form, twelve at a time, and every one
   of them waited out its own deadline in the queue that was already full.

   With no embedder routed, and for an entry with nothing to embed,
   :unembedded stays empty: the store decides about those itself."
  [entries]
  (let [pairs   (mapv embed-key entries)
        asked   (filterv some? pairs)
        held    (held-vectors asked)
        h->text (into {} (map (fn [[h text]] [h text])) asked)
        todo    (into [] (comp (map first) (remove held) (distinct)) asked)
        {:keys [vectors stopped]} (embed-cache/embed-some embed-bulk (mapv h->text todo))
        fresh   (into {} (filter val) (zipmap todo vectors))
        h->vec  (merge held fresh)
        failed? (string? stopped)
        lacks?  (fn [[h]] (and h (not (h->vec h))))
        missing (if failed? (into #{} (filter (comp lacks? pairs)) (range (count pairs))) #{})]
    (cond-> {:entries    (mapv (fn [e [h]]
                                 (cond-> e
                                   h          (assoc :content-hash h)
                                   (h->vec h) (assoc :embedding (h->vec h))))
                               entries pairs)
             :unembedded missing
             :counts     {:embedded (count fresh)
                          :reused   (- (count (remove lacks? asked)) (count fresh))
                          :failed   (count missing)}}
      failed? (assoc :error stopped))))

(m/=> attach-embeddings
      [:=> [:cat [:sequential :map]]
       [:map
        [:entries [:vector :map]]
        [:unembedded [:set [:int {:min 0}]]]
        [:counts [:map-of [:enum :embedded :reused :failed] [:int {:min 0}]]]
        [:error {:optional true} :string]]])

(defn get-embedding-provider
  "Get the current embedding provider.
   Returns nil when the host does not expose that optional capability."
  []
  (ports/invoke-or :embedding/provider nil))

(defn embedding-configured?
  "Check if an embedding provider is configured and available.
   Returns nil when the host does not expose that optional capability."
  []
  (ports/invoke-or :embedding/configured? nil))
