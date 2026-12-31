(ns hive-carto.cartography.handlers.scan-state-interrupted-test
  "A scan that DIED must not report as a scan that never STARTED."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-carto.cartography.handlers.scan-state :as sstate]
            [hive-carto.cartography.handlers.status-view :as sv]))

(defn- isolated-scan-state [f]
  (let [prior @sstate/scan-state]
    (try
      (reset! sstate/scan-state {})
      (f)
      (finally (reset! sstate/scan-state prior)))))

(use-fixtures :each isolated-scan-state)

(deftest orphan-keeps-its-start-and-never-fabricates-an-end
  (testing "the interrupted stamp preserves prior keys and leaves :finished-at unset"
    (let [running {:status :running :started-at 1000 :scheduled-at 900}
          out     (sstate/orphan->interrupted running 5000)]
      (is (= :interrupted (:status out)))
      (is (= 5000 (:interrupted-at out)))
      (is (= 1000 (:started-at out)) "the start is the only timestamp actually observed")
      (is (= 900 (:scheduled-at out)))
      (is (not (contains? out :finished-at))
          "an end time would invent a duration nobody measured"))))

(deftest a-died-scan-is-not-a-scan-that-never-ran
  (testing "reconciliation rewrites the orphan row instead of retracting it"
    (let [persisted (atom {})
          rows      [[1 "hive-mcp" (pr-str {:status :running :started-at 1000})]
                     [2 "hive-dsl" (pr-str {:status :done :started-at 10 :finished-at 20})]]
          out       (sstate/reconcile-orphan-scan-states!*
                     {:query       (fn [_] rows)
                      :persist!    (fn [pid state] (swap! persisted assoc pid state))
                      :detected-at 5000})]
      (is (= [{:eid 1 :pid "hive-mcp"}] (:interrupted out)))
      (is (= 2 (:scanned out)))
      (is (= :interrupted (:status (get @persisted "hive-mcp")))
          "the row must survive as evidence; retracting it reports 'never run'")
      (is (nil? (get @persisted "hive-dsl"))
          "a row already in a terminal state is left alone")
      (is (= :interrupted (:status (get @sstate/scan-state "hive-mcp")))
          "atom and persisted row must agree, or the next hydrate resurrects :running"))))

(deftest reconciliation-is-idempotent
  (testing "a second pass finds nothing, because :interrupted is terminal"
    (let [rows [[1 "hive-mcp" (pr-str {:status :interrupted :started-at 1000
                                       :interrupted-at 5000})]]
          out  (sstate/reconcile-orphan-scan-states!*
                {:query       (fn [_] rows)
                 :persist!    (fn [_ _] nil)
                 :detected-at 9000})]
      (is (= [] (:interrupted out)))
      (is (= 1 (:scanned out))))))

(deftest interrupted-status-reads-as-interrupted-not-idle
  (testing "the status view names the outcome and withholds a duration it cannot know"
    (let [view (sv/render "hive-mcp"
                          {:status :interrupted :started-at 1000 :interrupted-at 5000}
                          {:now-ms 9999})]
      (is (= "interrupted" (:status view)))
      (is (= 1000 (:started-at view)))
      (is (= 5000 (:detected-at view)))
      (is (not (contains? view :elapsed-ms))
          "elapsed would climb against wall-clock forever and read as progress")
      (is (re-find #"never completed" (:message view))))))
