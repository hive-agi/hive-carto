;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.repository.temporal-test
  "Integration contract for TemporalCartoRepo: as-of / history time-travel reads
   over an ITemporalKGStore.

   The subject here IS the integration — whether the repo drives a real
   bitemporal engine correctly — so it needs one. The engine is resolved at run
   time instead of required, so this namespace LOADS on the committed test
   classpath and SKIPS by name when no engine is present."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-dsl.result :as r]
            [hive-spi.kg.protocol :as kg]
            [hive-carto.cartography.test-support.carto-isolation :as iso]
            [hive-carto.cartography.repository :as repo]
            [hive-carto.cartography.repository.temporal :as temporal]))

(def ^:private engine
  "The bitemporal engine's api fns, or nil when none is on the classpath."
  (delay
    (let [v (fn [n] (try (requiring-resolve (symbol "datahike.api" n))
                         (catch Throwable _ nil)))]
      (when-let [connect (v "connect")]
        {:create-database (v "create-database")
         :connect         connect
         :db              (v "db")
         :history         (v "history")
         :as-of           (v "as-of")
         :since           (v "since")
         :q               (v "q")
         :transact        (v "transact")}))))

(defrecord ConnTemporalStore [conn e]
  kg/ITemporalKGStore
  (history-db [_] ((:history e) ((:db e) conn)))
  (as-of-db [_ tx-or-time] ((:as-of e) ((:db e) conn) tx-or-time))
  (since-db [_ tx-or-time] ((:since e) ((:db e) conn) tx-or-time))
  (query-history [this q] ((:q e) q (kg/history-db this)))
  (query-history [this q inputs] (apply (:q e) q (kg/history-db this) inputs))
  (query-as-of [this tx-or-time q] ((:q e) q (kg/as-of-db this tx-or-time)))
  (query-as-of [this tx-or-time q inputs]
    (apply (:q e) q (kg/as-of-db this tx-or-time) inputs)))

(defn- fresh-conn [e]
  (let [cfg {:store {:backend :memory :id (java.util.UUID/randomUUID)}
             :schema-flexibility :read :index :datahike.index/persistent-set}]
    ((:create-database e) cfg)
    ((:connect e) cfg)))

(def ^:private count-spec '[:find (count ?e) . :where [?e :kg-edge/id]])

(deftest as-of-and-history-time-travel
  (if-let [e @engine]
    (let [conn  (fresh-conn e)
          r1    ((:transact e) conn [{:kg-edge/id "e1" :kg-edge/from "A" :kg-edge/to "B" :kg-edge/scope "s"}])
          t1    (:max-tx (:db-after r1))
          _     ((:transact e) conn [{:kg-edge/id "e2" :kg-edge/from "B" :kg-edge/to "C" :kg-edge/scope "s"}])
          repo* (temporal/->temporal-repo (->ConnTemporalStore conn e))]
      (is (satisfies? repo/ITemporalCartoRead repo*) "is a direct ITemporalCartoRead impl")
      (testing "as-of an earlier tx sees only the edges present then"
        (let [res (repo/as-of repo* {:datalog count-spec} t1)]
          (is (r/ok? res))
          (is (= [1] (:results (:ok res))) "only e1 existed at t1")
          (is (= t1 (:as-of (:ok res))))))
      (testing "as-of the current db sees all edges"
        (let [res (repo/as-of repo* {:datalog count-spec} (:max-tx ((:db e) conn)))]
          (is (r/ok? res))
          (is (= [2] (:results (:ok res))))))
      (testing "history surfaces an entity's datom timeline"
        (let [res (repo/history repo* "e1")]
          (is (r/ok? res))
          (is (= "e1" (:entity (:ok res))))
          (is (some (fn [[a v _ added]] (and (= :kg-edge/from a) (= "A" v) (true? added)))
                    (:history (:ok res)))
              "e1's :kg-edge/from = A was asserted")))
      (testing "a bare datalog-vector spec also works"
        (let [res (repo/as-of repo* count-spec t1)]
          (is (r/ok? res))
          (is (= [1] (:results (:ok res))))))
      (testing "a malformed spec degrades to a typed error, never throws"
        (let [res (repo/as-of repo* {:datalog '[:find ?e :where [(boom)]]} t1)]
          (is (r/err? res))
          (is (= :carto/temporal-failed (:error res))))))
    ;; `(is (nil? @engine) "SKIPPED: ...")` PASSED here, and clojure.test prints
    ;; a message only on failure — so the skip was never reported.
    (iso/skip-note! "as-of-and-history-time-travel"
                    "no bitemporal engine on this classpath — the time-travel contract went unexercised (see [CARTO-TEMPORAL-CONFORMANCE])")))
