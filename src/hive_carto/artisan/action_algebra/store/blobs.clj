;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.store.blobs
  "Action Algebra — content-addressed blob store for ActionCommit snapshots.

   The on-disk snapshot is {path -> content|::absent}. Naively serializing it
   full-bytes per commit stores identical content N times. We project the map
   at write time into:
     :refs   {path -> {:blob/hash h}|::absent}   (small; into :commit/snapshot-edn)
     :blobs  [{:blob/hash :blob/content :blob/byte-count} ...]
   and rehydrate on read. `:blob/hash` is `:db.unique/identity`, so the dedup
   falls out of datahike's upsert semantics. Legacy commits whose snapshot
   values are raw strings load unchanged (back-compat is per-value).

   PURE / dependency-inverted: the read-side `resolve-blob` / `refs->snapshot`
   take a `query-fn` (the store's `query`), so this ns has no load-time
   dependency on the connection or on `store` — extracted from store.clj for
   SRP (CARTO-RBT-A1s)."
  (:require [malli.core :as m]))

(def absent-sentinel
  "Mirror of `hive-carto.carto-editing.patch-apply/absent` — a keyword
   literal so this ns has no load-time dep on patch-apply."
  :hive-carto.carto-editing.patch-apply/absent)

(defn hash-content
  "SHA-256 hex of `s` (UTF-8 bytes). Stable, collision-resistant
   content-address used as the blob primary key."
  ^String [^String s]
  (let [md (java.security.MessageDigest/getInstance "SHA-256")
        bs (.digest md (.getBytes s "UTF-8"))
        sb (StringBuilder. 64)]
    (doseq [b bs] (.append sb (format "%02x" b)))
    (.toString sb)))

(def Sha256Hex
  "Lower-case hex SHA-256: 64 chars."
  [:re {:gen/fmap #'hash-content :gen/schema :string} #"^[0-9a-f]{64}$"])

(m/=> hash-content [:=> [:cat :string] Sha256Hex])

(defn- blob-ref?
  "True iff `v` is the {:blob/hash h} marker emitted by the dedup path."
  [v]
  (and (map? v) (string? (:blob/hash v))))

(defn snapshot->refs+blobs
  "Project an in-memory snapshot `{path -> content|::absent}` into the
   dehydrated refs map written to `:commit/snapshot-edn` plus the blob
   entities to tx alongside the commit. Identical content collapses to one
   blob entity by virtue of `:blob/hash` `:db.unique/identity`."
  [snapshot]
  (reduce-kv
   (fn [acc path content]
     (cond
       (= content absent-sentinel)
       (update acc :refs assoc path absent-sentinel)

       (string? content)
       (let [h  (hash-content content)
             bc (alength (.getBytes ^String content "UTF-8"))]
         (-> acc
             (update :refs assoc path {:blob/hash h})
             (update :blobs conj {:blob/hash       h
                                  :blob/content    content
                                  :blob/byte-count bc})))

       :else
       ;; Unknown value shape — pass through unchanged so legacy /
       ;; future-shaped values don't corrupt the snapshot.
       (update acc :refs assoc path content)))
   {:refs {} :blobs []}
   (or snapshot {})))

(def Blob
  "One content blob entity, keyed by its content hash."
  [:map [:blob/hash Sha256Hex] [:blob/content :string] [:blob/byte-count [:int {:min 0}]]])

(def Snapshot
  "On-disk snapshot `{path -> content|::absent}`. Values of any other shape
   pass through unchanged (legacy / future-shaped values)."
  [:maybe [:map-of :any :any]])

(m/=> snapshot->refs+blobs
  [:=> [:cat Snapshot] [:map [:refs [:map-of :any :any]] [:blobs [:vector Blob]]]])

(defn resolve-blob
  "Fetch a blob body by hash, or nil when absent. The inline `:blob/content`
   datom (via `query-fn`) is read first: every blob written before bodies
   moved to files is inline. Then `file-fn` (hash -> body or nil), the blob
   file store, when one is given."
  ([query-fn hash] (resolve-blob query-fn nil hash))
  ([query-fn file-fn hash]
   (when hash
     (or (query-fn '[:find ?c .
                     :in $ ?h
                     :where [?b :blob/hash ?h] [?b :blob/content ?c]]
                   hash)
         (when file-fn (file-fn hash))))))

(m/=> resolve-blob [:function
                    [:=> [:cat ifn? [:maybe :string]] :any]
                    [:=> [:cat ifn? [:maybe ifn?] [:maybe :string]] :any]])

(defn refs->snapshot
  "Rehydrate a stored refs map back into the on-disk snapshot shape
   `{path -> content|::absent}`, resolving blob bodies with `resolve-blob`
   (inline datom first, then `file-fn`). Pre-dedup commits whose values are
   raw strings load unchanged."
  ([query-fn refs] (refs->snapshot query-fn nil refs))
  ([query-fn file-fn refs]
   (reduce-kv
    (fn [acc path v]
      (cond
        (= v absent-sentinel)
        (assoc acc path v)

        (blob-ref? v)
        (assoc acc path (or (resolve-blob query-fn file-fn (:blob/hash v)) v))

        :else
        (assoc acc path v)))
    {}
    (or refs {}))))

(m/=> refs->snapshot [:function
                      [:=> [:cat ifn? Snapshot] [:map-of :any :any]]
                      [:=> [:cat ifn? [:maybe ifn?] Snapshot] [:map-of :any :any]]])
