;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.repository.schema-adapter
  "Single canonical attr-spec for :kg-edge/* + :disc/*, with per-backend
   producers (datascript / datalevin / datahike).

   One source of truth: `attr-spec` is a map attr -> {:type :card :unique?
   :index? :doc}. Backend producers project it into the shape each store
   wants. Additive: extending attr-spec extends every backend at once.")

(defprotocol ISchemaAdapter
  "Project the canonical attr-spec into a backend-specific schema map."
  (datascript-schema [this] "DataScript {attr -> {:db/...}} (omits :db/valueType).")
  (datalevin-schema [this] "Datalevin {attr -> {:db/valueType ...}}.")
  (datahike-schema [this] "Datahike :db/ident vector-of-maps schema."))

(def attr-spec
  "Canonical carto attr-spec. :type is the Datalevin/Datahike value type."
  {:kg-edge/id            {:type :db.type/string  :card :one :unique? :db.unique/identity :index? true  :doc "Stable edge UUID."}
   :kg-edge/from          {:type :db.type/string  :card :one :index? true  :doc "Source node UUID (qn,scope v5)."}
   :kg-edge/to            {:type :db.type/string  :card :one :index? true  :doc "Target node UUID (qn,scope v5)."}
   :kg-edge/relation      {:type :db.type/keyword :card :one :index? true  :doc ":depends-on | :implements."}
   :kg-edge/scope         {:type :db.type/string  :card :one :index? true  :doc "Project-id or path scope."}
   :kg-edge/confidence    {:type :db.type/double  :card :one :doc "Edge confidence 0..1."}
   :kg-edge/created-by    {:type :db.type/string  :card :one :doc "Minting agent/process."}
   :kg-edge/created-at    {:type :db.type/instant :card :one :doc "Edge creation instant."}
   :kg-edge/last-verified {:type :db.type/instant :card :one :doc "Last re-scan verification."}
   :kg-edge/source-type   {:type :db.type/keyword :card :one :doc "Provenance class."}
   :kg-edge/file          {:type :db.type/string  :card :one :index? true :doc "Call-site source file, when known."}
   :kg-edge/line          {:type :db.type/long    :card :one :doc "Call-site source line, when known."}
   :kg-edge/col           {:type :db.type/long    :card :one :doc "Call-site source column, when known."}

   :disc/path             {:type :db.type/string  :card :one :unique? :db.unique/identity :index? true :doc "File path (disc identity)."}
   :disc/project-id       {:type :db.type/string  :card :one :index? true :doc "Owning project scope."}
   :disc/content-hash     {:type :db.type/string  :card :one :doc "Content hash at analysis."}
   :disc/git-commit       {:type :db.type/string  :card :one :doc "Git commit at analysis."}
   :disc/analyzed-at      {:type :db.type/instant :card :one :doc "Last analysis instant."}
   :disc/last-read-at     {:type :db.type/instant :card :one :doc "Last agent read instant."}
   :disc/read-count       {:type :db.type/long    :card :one :doc "Agent read count."}
   :disc/certainty-alpha  {:type :db.type/double  :card :one :doc "Beta alpha (grounding)."}
   :disc/certainty-beta   {:type :db.type/double  :card :one :doc "Beta beta (grounding)."}
   :disc/volatility-class {:type :db.type/keyword :card :one :doc ":stable | :moderate | :volatile."}
   :disc/last-observation {:type :db.type/instant :card :one :doc "Certainty last-updated instant."}})

(defn- ds-card [card] (if (= card :many) :db.cardinality/many :db.cardinality/one))

(defn- ->datascript
  [spec]
  (reduce-kv
   (fn [acc attr {:keys [card unique? index?]}]
     (let [m (cond-> {:db/cardinality (ds-card card)}
               unique? (assoc :db/unique unique?)
               (and index? (not unique?)) (assoc :db/index true))]
       (assoc acc attr m)))
   {} spec))

(defn- ->datalevin
  [spec]
  (reduce-kv
   (fn [acc attr {:keys [type card unique? index?]}]
     (let [m (cond-> {:db/valueType type :db/cardinality (ds-card card)}
               unique? (assoc :db/unique unique?)
               (and index? (not unique?)) (assoc :db/index true))]
       (assoc acc attr m)))
   {} spec))

(defn- ->datahike
  [spec]
  (reduce-kv
   (fn [acc attr {:keys [type card unique? index?]}]
     (conj acc (cond-> {:db/ident attr
                        :db/valueType type
                        :db/cardinality (ds-card card)}
                 unique? (assoc :db/unique unique?)
                 (and index? (not unique?)) (assoc :db/index true))))
   [] spec))

(defrecord CartoSchemaAdapter [spec]
  ISchemaAdapter
  (datascript-schema [_] (->datascript spec))
  (datalevin-schema  [_] (->datalevin spec))
  (datahike-schema   [_] (->datahike spec)))

(defn make-schema-adapter
  "Construct the canonical carto schema adapter (default attr-spec)."
  ([] (make-schema-adapter attr-spec))
  ([spec] (->CartoSchemaAdapter spec)))
