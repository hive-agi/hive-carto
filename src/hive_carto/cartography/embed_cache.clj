;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.embed-cache
  "Embedding vectors keyed by the SHA-256 of the text they embed, so content
   indexed again — the untouched forms of a rewritten file, a worktree's first
   index of files its parent already holds — is not embedded again.

   Process-local and bounded: at most `max-entries` vectors, held as double
   arrays and returned as the same vectors of Doubles the embedder answers."
  (:require [malli.core :as m])
  (:import [java.security MessageDigest]))

(def max-entries
  "Vectors held before the cache is cleared wholesale."
  4096)

(defonce ^:private cache (atom {}))

(defn text-key
  "SHA-256 of `text` (UTF-8) as a hex string. Pure."
  [^String text]
  (.toString (BigInteger. 1 (.digest (MessageDigest/getInstance "SHA-256")
                                     (.getBytes text "UTF-8")))
             16))

(defn clear!
  "Forget every cached vector. -> nil."
  []
  (reset! cache {})
  nil)

(defn cached
  "The vector held for `text`, or nil."
  [text]
  (some-> (get @cache (text-key text)) vec))

(defn- remember!
  "Hold `k->vec`, clearing the cache first when it would pass `max-entries`."
  [k->vec]
  (swap! cache (fn [m]
                 (into (if (> (+ (count m) (count k->vec)) max-entries) {} m)
                       (map (fn [[k v]] [k (double-array v)]))
                       k->vec))))

(defn embed-batch
  "Embeddings for `texts`, positionally. Only texts not already cached reach
   `embed-fn` ((fn [texts] -> vectors)), each distinct text once. nil when
   `embed-fn` answers nil or a different count than it was asked for, so the
   caller can degrade exactly as it would for a failed batch."
  [embed-fn texts]
  (let [ks      (mapv text-key texts)
        known   @cache
        k->text (zipmap ks texts)
        missing (into [] (comp (distinct) (remove #(contains? known %))) ks)
        fresh   (when (seq missing) (embed-fn (mapv k->text missing)))]
    (when (or (empty? missing) (= (count fresh) (count missing)))
      (let [k->fresh (zipmap missing fresh)]
        (when (seq k->fresh) (remember! k->fresh))
        (mapv (fn [k] (or (get k->fresh k) (vec (get known k)))) ks)))))

(def chunk-size
  "Texts `embed-some` sends in one embed call: the most one failure can lose.
   The host's bulk port splits a longer call into chunks of this size anyway."
  8)

(defn- answer
  "One chunk through `embed-fn`: {:vectors vs}, or {:stopped why} with why
   :no-answer for a nil answer and a message for a throw or a miscount."
  [embed-fn texts]
  (let [vs (try (embed-fn texts)
                (catch Exception e {::threw (or (ex-message e) (str e))}))]
    (cond
      (nil? vs)                                           {:stopped :no-answer}
      (::threw vs)                                        {:stopped (::threw vs)}
      (and (sequential? vs) (= (count vs) (count texts))) {:vectors vs}
      :else {:stopped (str "the embedder answered " (count vs) " vectors for "
                           (count texts) " texts")})))

(defn embed-some
  "Embeddings for `texts`, positionally, nil for a text that got none:
   {:vectors [...] :stopped why?}. Only distinct texts not already cached reach
   `embed-fn`, `chunk-size` at a time, and each chunk is cached as soon as it
   answers. So a failure costs the chunk it hit and the ones after it, never
   the ones before, and an embedder that has just failed is not asked again
   in this call. :stopped is absent when every text got a vector; it is
   :no-answer when the embedder answered nil (none is routed), else a message."
  [embed-fn texts]
  (let [ks      (mapv text-key texts)
        k->text (zipmap ks texts)
        known   (select-keys @cache ks)
        [fresh stopped]
        (loop [[chunk & more] (partition-all chunk-size (remove known (distinct ks)))
               got            {}]
          (if (nil? chunk)
            [got nil]
            (let [{:keys [vectors stopped]} (answer embed-fn (mapv k->text chunk))]
              (if stopped
                [got stopped]
                (let [k->vec (zipmap chunk vectors)]
                  (remember! k->vec)
                  (recur more (into got k->vec)))))))]
    (cond-> {:vectors (mapv (fn [k] (or (get fresh k) (some-> (get known k) vec))) ks)}
      stopped (assoc :stopped stopped))))

(m/=> embed-some [:=> [:cat ifn? [:sequential :string]]
                  [:map
                   [:vectors [:vector [:maybe [:sequential number?]]]]
                   [:stopped {:optional true} [:or [:= :no-answer] :string]]]])
