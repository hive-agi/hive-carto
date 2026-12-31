(ns hive-carto.carto-editing.events-test
  (:require [clojure.test :refer [deftest is]]
            [hive-carto.carto-editing.events :as events]))

(deftest carto-mutation-handler-is-advisory
  (is (= {} (events/handle-carto-mutation
             {}
             [:carto/mutation
              {:operation :move-namespace
               :stage :carto.mutation/apply
               :scope "scope-x"}]))))

(deftest register-events-wires-carto-mutation
  (let [registered (atom [])
        effects    (atom [])
        resolve-fn (fn [sym]
                     (case (str sym)
                       "hive.events/reg-event-fx"
                       (fn [event-key interceptors handler]
                         (swap! registered conj [event-key interceptors handler]))

                       "hive.events/reg-fx"
                       (fn [effect-key handler]
                         (swap! effects conj [effect-key handler]))

                       "hive.events/dispatch-sync"
                       (fn [_event] nil)

                       nil))]
    (with-redefs-fn {#'events/try-resolve-sym resolve-fn}
      (fn []
        (events/register-events!)
        (let [event-map (into {} (map (juxt first identity)) @registered)
              [_ interceptors handler] (get event-map :carto/mutation)]
          (is (contains? event-map :carto/mutation))
          (is (= [] interceptors))
          (is (= {} (handler {} [:carto/mutation
                                 {:operation :move-namespace
                                  :stage :carto.mutation/succeeded
                                  :scope "scope-x"}]))))))))