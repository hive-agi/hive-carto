;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.store.refs
  "Action Algebra — named refs over the ActionLog (CARTO-RBT-A1).

   Generalizes the single `:log/head` head-pointer into named refs: each ref is
   a `{:ref/name :ref/commit-id}` entity keyed by `:ref/name`
   (`:db.unique/identity`), so `set-ref!` is an idempotent upsert. HEAD is just
   the ref named `head-ref-name`; the store's `head-commit`/`set-head!` delegate
   here (with a legacy `:log/head` read-fallback for pre-A1 on-disk DBs).

   PURE / dependency-inverted: every fn takes the store's `transact-fn` /
   `query-fn`, so this ns never touches the connection directly. Schema lives in
   norm 005-named-refs.edn."
  (:require [malli.core :as m]))

(def head-ref-name
  "The ref name the ActionLog HEAD pointer is stored under."
  "HEAD")

(defn set-ref!
  "Point ref `ref-name` at `commit-id` (nil/empty ⇒ unborn ref). Idempotent
   upsert via `:ref/name` `:db.unique/identity`. Returns nil."
  [transact-fn ref-name commit-id]
  (transact-fn [{:ref/name ref-name :ref/commit-id (or commit-id "")}])
  nil)

(m/=> set-ref! [:=> [:cat ifn? :string [:maybe :string]] :nil])

(defn ref-commit-id
  "The commit id ref `ref-name` points at, or nil when the ref is absent or
   unborn (empty-string sentinel)."
  [query-fn ref-name]
  (let [cid (query-fn '[:find ?cid .
                        :in $ ?n
                        :where [?r :ref/name ?n] [?r :ref/commit-id ?cid]]
                      ref-name)]
    (when (and cid (not= "" cid)) cid)))

(m/=> ref-commit-id [:=> [:cat ifn? :string] :any])

(defn ref-exists?
  "True iff a ref entity named `ref-name` exists (born OR unborn). Lets the
   store treat a present-but-unborn ref as authoritative instead of falling
   back to the legacy `:log/head` pointer."
  [query-fn ref-name]
  (boolean (query-fn '[:find ?r .
                       :in $ ?n
                       :where [?r :ref/name ?n]]
                     ref-name)))

(m/=> ref-exists? [:=> [:cat ifn? :string] :boolean])

(defn list-refs
  "Map of {ref-name -> commit-id|nil} for every ref. Unborn refs map to nil."
  [query-fn]
  (->> (query-fn '[:find ?n ?cid
                   :where [?r :ref/name ?n] [?r :ref/commit-id ?cid]])
       (into {} (map (fn [[n cid]] [n (when (not= "" cid) cid)])))))

(m/=> list-refs [:=> [:cat ifn?] [:map-of :string [:maybe :string]]])

(defn delete-ref!
  "Retract ref `ref-name` entirely. Returns nil."
  [transact-fn ref-name]
  (transact-fn [[:db/retractEntity [:ref/name ref-name]]])
  nil)

(m/=> delete-ref! [:=> [:cat ifn? :string] :nil])