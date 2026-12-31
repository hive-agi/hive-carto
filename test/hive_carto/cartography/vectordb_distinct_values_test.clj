(ns hive-carto.cartography.vectordb-distinct-values-test
  "vectordb-facade/distinct-values: routed to the :carto store's backend when
   it declares :distinct-values, refused with :carto/capability-absent when
   it does not."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-spi.memory.ports :as memory]
            [hive-carto.cartography.vectordb.base :as base]
            [hive-carto.cartography.vectordb.read :as read]
            [hive-carto.cartography.vectordb-facade :as facade]))

(defn- store-with [capabilities]
  (reify memory/IMemoryStore
    (store-status [_] {:backend "stub" :capabilities capabilities})))

(deftest a-capable-store-answers-through-the-facade
  (let [seen  (atom nil)
        store (store-with [:embed-text :distinct-values])]
    (with-redefs [base/carto-store (constantly store)
                  read/distinct-values-fn
                  (fn [s] (when (some #{:distinct-values} (:capabilities (memory/store-status s)))
                            (fn [backend field opts]
                              (reset! seen [backend field opts])
                              [{:value "p" :count 2}])))]
      (is (true? (facade/distinct-values-capable?)))
      (is (= [{:value "p" :count 2}] (facade/distinct-values "project-id" :limit 5)))
      (is (= [store "project-id" {:limit 5}] @seen) "the backend store, the field, the opts"))))

(deftest a-store-without-the-capability-is-refused
  (with-redefs [base/carto-store (constantly (store-with [:embed-text]))]
    (is (false? (facade/distinct-values-capable?)))
    (let [e (try (facade/distinct-values "project-id") nil
                 (catch clojure.lang.ExceptionInfo e e))]
      (is (= :carto/capability-absent (:error (ex-data e)))))))

(deftest no-store-is-not-capable
  (with-redefs [base/carto-store #(throw (ex-info "none" {:error :carto/store-unavailable}))]
    (testing "capable? never throws"
      (is (false? (facade/distinct-values-capable?))))))
