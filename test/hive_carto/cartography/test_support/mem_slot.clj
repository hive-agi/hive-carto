;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.test-support.mem-slot
  "An in-memory KG slot store, built from hive-carto's own committed deps.

   Exists so the store-dependent tier of the suite can RUN. Before
   `cartography.slots` there was no seam to substitute at: every reader named
   a hive-mcp var directly, so a test without that host on the classpath could
   only skip — which is what ~40 assertions did, everywhere, always.

   Backed by datahike with `:backend :mem`, already a committed dependency.
   `:schema-flexibility :read` so synthetic edges need no schema declaration;
   these stores hold a handful of rows for the length of one test.

   Install with `ports` (see `port-map`); each call to `create!` is a fresh,
   isolated database.

   This is the ONE test namespace that names the engine. Tests seed and
   observe the store through `transact!`, `q` and `bridges` and treat the
   value `create!` returns as opaque, so swapping the backing store touches
   this file only (NO-VENDOR-IN-TESTS, an earlier bug report)."
  (:require [datahike.api :as d]))

(def unique-identity-attrs
  "Attributes the KG treats as UPSERT keys.

   Not optional decoration: `heal-scope!` and `add-carto-edge!` upsert by
   :kg-edge/id and are only idempotent because the real store declares it
   unique. Without this a second transact of the same id inserts a SECOND
   entity, and a test asserting idempotence fails against the store rather
   than against the code."
  [:kg-edge/id])

(defn create!
  "A fresh in-memory KG store. Returns {:conn conn :cfg cfg}.

   `:id` is a real UUID, not a string — konserve's memory store validates the
   type and throws otherwise. `:schema-flexibility :read` so synthetic rows
   need no declaration; the upsert keys are still declared explicitly."
  []
  (let [cfg  {:store              {:backend :memory
                                   :id      (java.util.UUID/randomUUID)}
              :schema-flexibility :read
              :keep-history?      false}
        _    (d/delete-database cfg)
        _    (d/create-database cfg)
        conn (d/connect cfg)]
    (d/transact conn
                (mapv (fn [a]
                        {:db/ident       a
                         :db/valueType   :db.type/string
                         :db/cardinality :db.cardinality/one
                         :db/unique      :db.unique/identity})
                      unique-identity-attrs))
    {:conn conn :cfg cfg}))

(defn destroy!
  "Release `store`. Safe to call twice.

   Releases the connection BEFORE deleting the database — datahike logs a
   :delete-unreleased-connections warning per store otherwise, which buries
   the suite's real output under one line per test."
  [{:keys [conn cfg]}]
  (when conn (d/release conn))
  (when cfg (d/delete-database cfg)))

(defn q
  "Run datalog `query` against `store`, with optional `inputs` bound after
   the DB. The stub's read side: a test observes the store through this, so
   it never has to name the engine behind it."
  [{:keys [conn]} query & inputs]
  (apply d/q query @conn inputs))

(defn transact!
  "Transact `tx-data` into `store`. The stub's write side, for seeding."
  [{:keys [conn]} tx-data]
  (d/transact conn (vec tx-data)))

(defn bridges
  "The `{:query :transact}` bridge map the reconcile sweeps take, routed at
   `store` (`:query` receives the inputs as one seq)."
  [store]
  {:query    (fn [query inputs] (apply q store query inputs))
   :transact (fn [tx-data] (transact! store tx-data))})

(defn port-map
  "The `runtime.ports` map routing every slot capability at `store`.

   Slot-agnostic on purpose: one in-memory database answers for whichever
   slot keyword a test names, so a test does not have to know that carto
   writes to :carto and the kg supertool to :default."
  [{:keys [conn] :as store}]
  {:kg/slot-query       (fn [_slot query & [inputs]]
                          (apply q store query inputs))
   :kg/slot-transact!   (fn [_slot tx-data]
                          (transact! store tx-data))
   :kg/slot-pull-entity (fn [_slot pattern eid]
                          (d/pull @conn pattern eid))
   :kg/slot-store       (fn [_slot] conn)})
