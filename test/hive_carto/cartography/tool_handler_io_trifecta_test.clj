(ns hive-carto.cartography.tool-handler-io-trifecta-test
  "Dispatch timeout workers use the shared IO executor while preserving call
   bindings and timeout behavior. The synthetic handlers need no carto store."
  (:require [clojure.test.check.generators :as gen]
            [hive-carto.cartography.tools :as tools]
            [hive-test.trifecta :refer [deftrifecta]]))

(def ^:dynamic *call-context* nil)

(defn- invoke [deadline-ms]
  (let [caller (Thread/currentThread)]
    (binding [*call-context* :caller]
      (@#'tools/invoke-with-timeout
       "probe"
       (fn [_] {:context *call-context*
                :worker? (not (identical? caller (Thread/currentThread)))})
       {} deadline-ms))))

(deftrifecta handler-io-contract
  hive-carto.cartography.tool-handler-io-trifecta-test/invoke
  {:golden-path "test/golden/hive-carto/tool-handler-io.edn"
   :cases {:bounded [1000] :unbounded [nil]}
   :apply? true
   :gen (gen/elements [[1000] [nil]])
   :pred (fn [answer] (and (= :caller (:context answer))
                           (boolean? (:worker? answer))))
   :mutations [["always-direct" (fn [_] {:context :caller :worker? false})]
               ["lost-bindings" (fn [_] {:context nil :worker? true})]]})
