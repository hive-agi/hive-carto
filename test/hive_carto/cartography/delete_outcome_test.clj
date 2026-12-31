(ns hive-carto.cartography.delete-outcome-test
  "A store answering delete-entry! with true deleted the entry; only nil,
   false, :success? false or an :error key is a failure."
  (:require [clojure.test.check.generators :as gen]
            [hive-carto.cartography.delete-outcome :as delete-outcome]
            [hive-test.trifecta :refer [deftrifecta]]))

(def answers
  [true false nil {} {:success? true} {:success? false} {:error "boom"}
   {:success? true :error "partial"} {:id "x"}])

(deftrifecta failed?
  hive-carto.cartography.delete-outcome/failed?
  {:golden-path "test/golden/cartography/delete-outcome.edn"
   :cases       (into {} (map (fn [a] [(pr-str a) a])) answers)
   :gen         (gen/elements answers)
   :pred        boolean?
   :num-tests   50
   :mutations   [["true-is-failure"   (fn [r] (or (not (map? r)) (contains? r :error)))]
                 ["contains-on-any"   (fn [r] (or (nil? r) (and (map? r) (contains? r :error))))]]})
