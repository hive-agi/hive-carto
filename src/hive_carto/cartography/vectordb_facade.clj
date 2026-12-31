;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.vectordb-facade
  "Backend-agnostic facade for cartography snippet operations.

   Every call is routed to the store registered under the :carto slot via
   protocols.memory/get-store :carto. Cartography snippets (type=snippet,
   tags contain 'carto') live on a dedicated backend (typically qdrant via
   hive-qdrant addon) so they do not pollute the general memory store.

   This namespace is ONLY the public surface. The work lives one stratum
   down, one namespace per responsibility:

     vectordb.base       :carto store resolution, read-model write notice
     vectordb.ids        pure id / content-hash helpers
     vectordb.embedding  embed text, batch attach over embed-cache
     vectordb.read       get / query / count / search under deadline+breaker
     vectordb.write      index / update
     vectordb.delete     delete one / many (batch-delete port, per-id fallback)

   Each name here is a thin defn that calls through the target VAR, never
   `(def x other/x)`: the call derefs the var each time, so reloading a
   target namespace is visible here and to every caller that reaches this
   namespace by quoted symbol (requiring-resolve, try-resolve). The deadline
   vars stay in `vectordb-deadline`, read where the read happens, so a
   `binding` of them reaches every read through this facade."
  (:require [hive-carto.cartography.vectordb.base :as base]
            [hive-carto.cartography.vectordb.ids :as ids]
            [hive-carto.cartography.vectordb.embedding :as embedding]
            [hive-carto.cartography.vectordb.read :as read]
            [hive-carto.cartography.vectordb.write :as write]
            [hive-carto.cartography.vectordb.delete :as delete]
            [malli.core :as m]))

;;; ============================================================================
;;; Store
;;; ============================================================================

(defn available?
  "See `vectordb.base/available?`."
  []
  (base/available?))

;;; ============================================================================
;;; Reads
;;; ============================================================================

(defn get-entry-by-id
  "See `vectordb.read/get-entry-by-id`."
  [id]
  (read/get-entry-by-id id))

(defn get-entries-by-ids
  "See `vectordb.read/get-entries-by-ids`."
  [ids]
  (read/get-entries-by-ids ids))

(defn query-entries
  "See `vectordb.read/query-entries`."
  {:arglists '([& {:keys [project-id project-ids tags limit output-fields type
                          exclude-tags include-expired? include-content?]}])}
  [& opts]
  (apply read/query-entries opts))

(defn distinct-values
  "See `vectordb.read/distinct-values`."
  {:arglists '([field & {:keys [type project-id project-ids exclude-tags limit]}])}
  [field & opts]
  (apply read/distinct-values field opts))

(defn distinct-values-capable?
  "See `vectordb.read/distinct-values-capable?`."
  []
  (read/distinct-values-capable?))

(defn count-entries
  "See `vectordb.read/count-entries`."
  {:arglists '([& {:keys [project-id project-ids tags type exclude-tags include-expired?]}])}
  [& opts]
  (apply read/count-entries opts))

(defn query-raw-entries
  "See `vectordb.read/query-raw-entries`."
  [project-id limit]
  (read/query-raw-entries project-id limit))

(defn find-duplicate
  "See `vectordb.read/find-duplicate`."
  {:arglists '([type content-hash & {:keys [project-id]}])}
  [type content-hash & opts]
  (apply read/find-duplicate type content-hash opts))

(defn search-similar
  "See `vectordb.read/search-similar`."
  {:arglists '([query-text & {:keys [limit type project-ids exclude-tags]}])}
  [query-text & opts]
  (apply read/search-similar query-text opts))

;;; ============================================================================
;;; Writes
;;; ============================================================================

(defn index-memory-entry!
  "See `vectordb.write/index-memory-entry!`."
  [entry]
  (write/index-memory-entry! entry))

(defn index-memory-entries!
  "See `vectordb.write/index-memory-entries!`."
  [entries]
  (write/index-memory-entries! entries))

(defn update-entry!
  "See `vectordb.write/update-entry!`."
  [id updates]
  (write/update-entry! id updates))

(defn update-metadata!
  "See `vectordb.write/update-metadata!`."
  [id updates]
  (write/update-metadata! id updates))

(defn cleanup-expired!
  "See `vectordb.write/cleanup-expired!`."
  []
  (write/cleanup-expired!))

;;; ============================================================================
;;; Deletes
;;; ============================================================================

(defn delete-entry!
  "See `vectordb.delete/delete-entry!`."
  [id]
  (delete/delete-entry! id))

(defn delete-entries!
  "See `vectordb.delete/delete-entries!`."
  [ids]
  (delete/delete-entries! ids))

;;; ============================================================================
;;; Utilities
;;; ============================================================================

(defn distinct-ids
  "See `vectordb.ids/distinct-ids`."
  [ids]
  (ids/distinct-ids ids))

(defn content-hash
  "See `vectordb.ids/content-hash`."
  [content]
  (ids/content-hash content))

(defn generate-id
  "See `vectordb.ids/generate-id`."
  []
  (ids/generate-id))

(defn get-embedding-provider
  "See `vectordb.embedding/get-embedding-provider`."
  []
  (embedding/get-embedding-provider))

(defn embedding-configured?
  "See `vectordb.embedding/embedding-configured?`."
  []
  (embedding/embedding-configured?))

;;; ============================================================================
;;; Contracts. Every read and write throws ex-info {:error
;;; :carto/store-unavailable} when no :carto store is registered; the output
;;; schemas below describe the answer of a PRESENT store. Keyword-arg fns take
;;; their options as a flat [:* :any] tail.
;;; ============================================================================

(def EntryId
  "A snippet entry id."
  [:string {:gen/elements ["nope" "20261122163308-43c80d35"]}])

(def Entry
  "A stored snippet entry (open)."
  [:map [:id :string]])

(def NewEntry
  "An entry to index: the id is assigned when absent."
  [:map
   [:type {:optional true} [:or :string :keyword]]
   [:content {:optional true} [:maybe :string]]
   [:tags {:optional true} [:sequential :string]]])

(def DeleteReport
  "`delete-entries!` outcome, in id order."
  [:map [:requested [:int {:min 0}]] [:deleted [:int {:min 0}]]
   [:deleted-ids [:vector :any]] [:failed [:vector :map]]])

(def Sha256Hex
  "A SHA-256 hex digest."
  [:re #"^[0-9a-f]{64}$"])

(m/=> available? [:=> [:cat] :boolean])
(m/=> get-entry-by-id [:=> [:cat EntryId] [:maybe Entry]])
;; nil ids are dropped before the store is reached (vectordb-deadline-test).
(m/=> get-entries-by-ids [:=> [:cat [:sequential [:maybe EntryId]]] [:maybe [:sequential Entry]]])
(m/=> query-entries [:=> [:cat [:* :any]] [:sequential Entry]])
(m/=> distinct-values [:=> [:cat :keyword [:* :any]] [:sequential :any]])
(m/=> distinct-values-capable? [:=> [:cat] :boolean])
(m/=> count-entries [:=> [:cat [:* :any]] [:int {:min 0}]])
(m/=> query-raw-entries [:=> [:cat [:maybe :string] [:maybe [:int {:min 0}]]] [:sequential Entry]])
(m/=> find-duplicate [:=> [:cat [:or :string :keyword] [:maybe :string] [:* :any]] [:maybe Entry]])
(m/=> search-similar [:=> [:cat :string [:* :any]] [:sequential :any]])
(m/=> index-memory-entry! [:=> [:cat NewEntry] [:maybe EntryId]])
(m/=> index-memory-entries! [:=> [:cat [:sequential NewEntry]] [:maybe [:sequential [:maybe EntryId]]]])
(m/=> update-entry! [:=> [:cat EntryId map?] [:maybe Entry]])
(m/=> update-metadata! [:=> [:cat EntryId map?] [:maybe [:map [:mode :keyword] [:entry [:maybe Entry]]]]])
(m/=> cleanup-expired! [:=> [:cat] [:map [:count [:int {:min 0}]] [:deleted-ids [:sequential :any]]]])
(m/=> delete-entry! [:=> [:cat EntryId] :any])
(m/=> delete-entries! [:=> [:cat [:sequential [:maybe EntryId]]] DeleteReport])
(m/=> distinct-ids [:=> [:cat [:maybe [:sequential :any]]] [:vector :any]])
(m/=> content-hash [:=> [:cat :any] Sha256Hex])
(m/=> generate-id [:=> [:cat] [:re #"^\d{14}-[0-9a-f]{8}$"]])
(m/=> get-embedding-provider [:=> [:cat] :any])
(m/=> embedding-configured? [:=> [:cat] [:maybe :boolean]])
