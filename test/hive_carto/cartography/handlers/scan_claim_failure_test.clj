(ns hive-carto.cartography.handlers.scan-claim-failure-test
  (:require [clojure.test :refer [deftest is]]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-carto.cartography.handlers.scan-state :as state]
            [hive-carto.cartography.handlers.scan-state-store :as store]))

(defn claim-with-failing-kg
  "Use KG-shaped transact/query/pull ports that write and then fail.
   A fresh atom must not hydrate the abandoned queue."
  [{:keys [previous? skip-rollback?]}]
  (let [pid "failure-fixture"
        previous (when previous? {:status :done :scan-id "older" :finished-at 1})
        live (atom (if previous {pid previous} {}))
        kg (atom previous)
        transact (fn [tx]
                   (let [row (first tx)]
                     (if (vector? row)
                       (reset! kg nil)
                       (reset! kg (clojure.edn/read-string
                                   (:carto.scan-state/content row)))))
                   true)
        ports {:query (fn [_ _] (when @kg 1))
               :pull (fn [_ _] {:carto.scan-state/content (pr-str @kg)})
               :transact transact}
        rejected? (try
                    (state/claim-if-idle!** live
                      (fn [_ queued]
                        (transact [{:carto.scan-state/content (pr-str queued)}])
                        {:err :write-failed})
                      (fn [scope sid old]
                        (when-not skip-rollback?
                          (store/rollback-claim!* ports scope sid old)))
                      pid "/tmp/one" 1000)
                    false
                    (catch clojure.lang.ExceptionInfo _ true))]
    {:rejected? rejected?
     :atom @live
     :kg @kg
     :agree? (= (get @live pid) @kg)}))

(deftrifecta claim-kg-write-failure-rolls-back
  hive-carto.cartography.handlers.scan-claim-failure-test/claim-with-failing-kg
  {:golden-path "test/golden/cartography/claim-kg-write-failure-rolls-back.edn"
   :cases {:empty {:previous? false} :previous {:previous? true}}
   :pred (fn [{:keys [rejected? agree?]}] (and rejected? agree?))
   :property-type :pred
   :gen (gen/elements [{:previous? false} {:previous? true}])
   :num-tests 20
   :mutations [["skip-rollback" (fn [_ input]
                                  (claim-with-failing-kg (assoc input :skip-rollback? true)))]]})

(deftest failed-claim-never-hydrates-as-queued
  (doseq [old? [false true]]
    (let [{:keys [rejected? atom kg agree?]}
          (claim-with-failing-kg {:previous? old?})]
      (is rejected?)
      (is agree?)
      (is (not= :queued (:status kg)))
      (is (not= :queued (:status (get atom "failure-fixture")))))))
