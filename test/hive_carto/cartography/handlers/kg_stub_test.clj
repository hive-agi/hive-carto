;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.kg-stub-test
  "Unit tests for the KG-backed scan-state stub.

   Pins the seam between persist-state!*/hydrate-state!* and the KG
   connection. Uses a fake KG-fns map so the tests run without a live
   Datahike conn — stratified design lets us swap the lowest layer
   independently."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-carto.cartography.handlers.core :as core]
            [hive-carto.cartography.handlers.scan-state-store :as sss]
            [hive-carto.runtime.ports :as ports]))

(defn- fake-kg-fns
  "In-memory fake of the KG fns the stub uses.
   :transact upserts by :carto.scan-state/project-id (mirrors
   :db.unique/identity); :query / :pull read from the same store."
  []
  (let [store    (atom {}) ;; pid -> {:eid :content :updated-at}
        next-eid (atom 100)]
    {:store store
     :transact (fn [tx]
                 (doseq [{:carto.scan-state/keys [project-id content updated-at]} tx]
                   (let [eid (or (get-in @store [project-id :eid])
                                 (swap! next-eid inc))]
                     (swap! store assoc project-id
                            {:eid eid :content content :updated-at updated-at}))))
     :query (fn [_q pid]
              (get-in @store [pid :eid]))
     :pull (fn [_pat eid]
             (when-let [row (some (fn [[_ v]] (when (= eid (:eid v)) v))
                                  @store)]
               {:carto.scan-state/content    (:content row)
                :carto.scan-state/updated-at (:updated-at row)}))}))

(defn- stub-from-fake [fake]
  (sss/make-kg-scan-state-stub fake))

(deftest read-scan-state-entries-empty-on-miss
  (testing "no persisted entry → empty vector"
    (let [stub (stub-from-fake (fake-kg-fns))]
      (is (= [] ((:query stub) {:project-id "missing"}))))))

(deftest write-then-read-roundtrip
  (testing "add! followed by query returns the same content"
    (let [stub  (stub-from-fake (fake-kg-fns))
          pid   "hive-knowledge"
          payload "(pr-stred state)"]
      ((:add! stub) {:project-id pid :content payload})
      (let [[e] ((:query stub) {:project-id pid})]
        (is (= payload (:content e)))
        (is (some? (:id e)))))))

(deftest hydrate-prefers-newer-persisted-state-and-surfaces-warning
  (let [fake   (fake-kg-fns)
        stub   (stub-from-fake fake)
        pid    "coherence-pid"
        live   {:status :running :started-at 100}
        stored {:status :done :finished-at 200 :result {:snippets 1 :files 1 :edges 1}}]
    (reset! core/scan-state {pid live})
    (#'core/persist-state!* stub pid stored)
    (let [state (#'core/hydrate-state!* stub pid)]
      (is (= :done (:status state)))
      (is (= {:live-status :running
              :persisted-status :done
              :chosen-status :done}
             (:coherence-warning state)))
      (is (= state (get @core/scan-state pid))))))

(deftest add-is-upsert
  (testing "second add! replaces, never duplicates"
    (let [stub (stub-from-fake (fake-kg-fns))
          pid  "hive-mcp"]
      ((:add! stub) {:project-id pid :content "v1"})
      ((:add! stub) {:project-id pid :content "v2"})
      (let [es ((:query stub) {:project-id pid})]
        (is (= 1 (count es)))
        (is (= "v2" (-> es first :content)))))))

(deftest delete-is-noop
  (testing "delete! does not throw and does not mutate"
    (let [stub (stub-from-fake (fake-kg-fns))
          pid  "noop-project"]
      ((:add! stub) {:project-id pid :content "x"})
      (is (nil? ((:delete! stub) "any-eid")))
      (is (= 1 (count ((:query stub) {:project-id pid})))))))

(deftest resolver-returns-result
  (testing "resolve-scan-state-kg-fns returns ok with all three fns when a store
            provides every slot capability"
    (ports/with-ports {:kg/slot-store       (fn [_slot] :a-store)
                       :kg/slot-query       (fn [_slot _q & _] [])
                       :kg/slot-transact!   (fn [_slot _tx] {:tx-data []})
                       :kg/slot-pull-entity (fn [_slot _pattern _eid] nil)}
      (let [r (#'core/resolve-scan-state-kg-fns)]
        (is (some? (:ok r)))
        (is (= #{:query :transact :pull} (-> r :ok keys set))))))

  (testing "a store missing a capability is named, not silently degraded"
    (ports/with-ports {:kg/slot-query (fn [_slot _q & _] [])}
      (let [r (#'core/resolve-scan-state-kg-fns)]
        (is (nil? (:ok r)))
        (is (= :scan-state/kg-fns-missing (:err r)))
        (is (= #{:slots-ns :transact :pull} (-> r :data :missing))
            "every absent capability is reported, so the log says which")))))
