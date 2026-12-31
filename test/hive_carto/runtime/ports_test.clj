(ns hive-carto.runtime.ports-test
  (:require [clojure.test :refer [deftest is use-fixtures]]
            [hive-carto.runtime.ports :as ports]
            [hive-dsl.result :as r]
            [malli.core :as m]))

(use-fixtures :each
  (fn [f]
    (ports/clear!)
    (try (f) (finally (ports/clear!)))))

(deftest host-port-schema-has-teeth
  (is (m/validate ports/HostPorts {:memory/store (fn [_] nil)}))
  (is (not (m/validate ports/HostPorts {:memory/store :not-a-function})))
  (let [result (ports/install! {:memory/store :not-a-function})]
    (is (r/err? result))
    (is (= :carto/invalid-runtime-ports (:error result)))
    (is (empty? (ports/snapshot)))))

(deftest invoke-and-readiness-projection
  (is (r/ok? (ports/install! {:memory/store (fn [slot] [:store slot])})))
  (is (= [:store :carto] (ports/invoke! :memory/store :carto)))
  (is (= :fallback (ports/invoke-or :extension/get :fallback :missing)))
  (is (false? (:ready? (ports/status))))
  (is (some #{:kg/query} (:missing (ports/status))))
  (is (thrown-with-msg? clojure.lang.ExceptionInfo
                        #"runtime port unavailable"
                        (ports/invoke! :kg/query :carto []))))

(deftest with-ports-restores-previous-installation
  (ports/install! {:memory/store (constantly :before)})
  (ports/with-ports {:memory/store (constantly :inside)}
    (is (= :inside (ports/invoke! :memory/store :carto))))
  (is (= :before (ports/invoke! :memory/store :carto))))
