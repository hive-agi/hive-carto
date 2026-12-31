;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.settled-outcome
  "The durable record of a settled post-write pass: one :commit/index-outcome
   per commit in the action-log store (norm 011), so a write answered :pending
   stays readable by commit-id after the process that ran its pass is gone."
  (:require [clojure.edn :as edn]
            [hive-dsl.result :as r]
            [hive-carto.artisan.action-algebra.store :as store]
            [malli.core :as m]
            [hive-spi.log.ports :as log]))

(defn- encode
  "`outcome` as EDN text, independent of the caller's printer settings."
  [outcome]
  (binding [*print-namespace-maps* false
            *print-length*         nil
            *print-level*          nil
            *print-meta*           false]
    (pr-str outcome)))

(def ^:dynamic *journal*
  "The action-log port end-of-pass writes go through: {:query (fn [q & in])
   :transact! (fn [tx-data])}. Holds the store's Vars, so hot reload reaches
   it; a test binds a recording stub."
  {:query #'store/query :transact! #'store/transact!})

(defn end-of-pass-tx
  "PURE. The ONE tx-data vector that settles a post-write pass of commit
   `commit-id` in the action log: its settled index `outcome` and, with
   `clear-owed?`, the reset of its owed :commit/reproject-scope, on the same
   commit entity. [] when `stored?` is false: an upsert by :commit/id on an
   id the store does not hold would mint a ghost commit. Exposed as a value so
   a group-commit writer can batch the tx-data of many passes in one
   transaction."
  [commit-id stored? clear-owed? outcome]
  (if (and commit-id stored?)
    [(cond-> {:commit/id (str commit-id)}
       (some? outcome) (assoc :commit/index-outcome (encode outcome))
       clear-owed?     (assoc :commit/reproject-scope ""))]
    []))

(defn settle!
  "Boundary: write `end-of-pass-tx` for commit `commit-id` in ONE transact
   (one stored? query, then one write) through `*journal*`. ->
   {:recorded? bool :cleared? bool}, both false and nothing written when no
   such commit is stored or the write fails. Never throws: a failed write
   leaves the commit owed for reconcile."
  [commit-id clear-owed? outcome]
  (let [{:keys [query transact!]} *journal*]
    (r/rescue {:recorded? false :cleared? false}
      (let [stored? (boolean (and commit-id
                                  (some? (query '[:find ?e . :in $ ?id :where [?e :commit/id ?id]]
                                                (str commit-id)))))
            tx      (end-of-pass-tx commit-id stored? clear-owed? outcome)]
        (if (seq tx)
          (try
            (transact! tx)
            {:recorded? (some? outcome) :cleared? (boolean clear-owed?)}
            (catch Throwable t
              (log/warn "settle!: end-of-pass write failed for commit" (str commit-id)
                        "; it stays owed for reconcile:" (or (ex-message t) (str t)))
              {:recorded? false :cleared? false}))
          {:recorded? false :cleared? false})))))

(defn record!
  "Persist `outcome` as commit `commit-id`'s settled index outcome and return
   true; false, writing nothing, when no such commit is stored (an upsert would
   otherwise mint a commit entity with no history). Never throws."
  [commit-id outcome]
  (:recorded? (settle! commit-id false outcome)))

(defn lookup
  "The settled index outcome stored for `commit-id`, or nil when none was
   recorded (the pass has not settled, or ran before norm 011). Never throws."
  [commit-id]
  (r/rescue nil
    (when commit-id
      (some-> (store/query '[:find ?o . :in $ ?id
                             :where [?e :commit/id ?id] [?e :commit/index-outcome ?o]]
                           (str commit-id))
              edn/read-string))))

(m/=> record! [:=> [:cat :any :any] :boolean])
(m/=> lookup [:=> [:cat :any] [:maybe :map]])
