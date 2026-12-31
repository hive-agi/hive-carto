;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.scan.occurrence-migration-test
  "Safety gate for migrating legacy aggregate call edges after exact occurrence
   writes. The migration must share the normal reconcile no-nuke gate."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.config :as config]
            [hive-carto.cartography.reconcile :as reconcile]
            [hive-carto.cartography.scan.result :as result]
            [hive-carto.cartography.scope :as scope]))

(deftest occurrence-migration-runs-only-after-complete-write
  (let [sweeps              (atom [])
        migrations          (atom [])
        located-migrations  (atom [])
        params    {:mode :files :project-id "fixture" :scan-start (java.util.Date.)
                   :ids ["caller-id"] :legacy-aggregate-ids ["legacy-id"]
                   :legacy-aggregate-locations
                   [{:to "target-id" :relation :depends-on :source-type :automated
                     :file "/fixture/caller.clj" :line 12}]}]
    (with-redefs [config/reconcile-on-scan? (constantly true)
                  scope/invalidate-on-scan! (constantly nil)
                  reconcile/sweep-files! (fn [& xs] (swap! sweeps conj xs) {:retracted 2})
                  reconcile/retract-superseded-aggregate-edges!
                  (fn [& xs] (swap! migrations conj xs) {:retracted 3})
                  reconcile/retract-superseded-located-aggregate-edges!
                  (fn [& xs] (swap! located-migrations conj xs) {:retracted 4})]
      (testing "complete phase sweeps stale rows and migrates only proven aggregates"
        (is (= 9 (result/reconcile! (assoc params :write-ok? true))))
        (is (= 1 (count @sweeps)))
        (is (= [["fixture" ["legacy-id"]]] @migrations))
        (is (= [["fixture" (:legacy-aggregate-locations params)]]
               @located-migrations)))
      (testing "partial/failed phase invokes neither destructive operation"
        (reset! sweeps [])
        (reset! migrations [])
        (reset! located-migrations [])
        (is (= 0 (result/reconcile! (assoc params :write-ok? false))))
        (is (empty? @sweeps))
        (is (empty? @migrations))
        (is (empty? @located-migrations))))))
