(ns hive-carto.cartography.patterns.engine-registration-test
  "The :structural engine reaches hive-system through the registry port, and
   its class carries no reference to the source-shipped protocol interface,
   which is what keeps the AOT release compile from linking against it."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.patterns.engine :as engine]
            [hive-carto.cartography.patterns.system]
            [hive-system.pattern.core :as pattern]
            [hive-system.pattern.protocols :as proto]
            [hive-system.pattern.registry :as registry]))

(deftest structural-engine-is-registered-through-the-port
  (testing "registry/engine resolves :structural to carto's engine"
    (let [{:keys [ok error]} (registry/engine :structural)]
      (is (nil? error))
      (is (instance? hive_carto.cartography.patterns.engine.StructuralEngine ok))
      (is (= :structural (proto/engine-id ok)))))
  (testing "a named carto pattern dispatches to it end to end"
    (is (= {:ok true}
           (pattern/match? :carto/silent-catch "(try (x) (catch Throwable t nil))")))))

(deftest engine-class-names-no-protocol-interface
  (testing "IPatternEngine is extended, never implemented inline"
    (is (not-any? #(= "hive_system.pattern.protocols.IPatternEngine" (.getName ^Class %))
                  (.getInterfaces hive_carto.cartography.patterns.engine.StructuralEngine))))
  (testing "it still satisfies the protocol"
    (is (satisfies? proto/IPatternEngine (engine/make-engine)))))

(deftest re-registration-replaces-in-place
  (let [fresh (engine/make-engine)]
    (is (= fresh (registry/register-engine! fresh)))
    (is (= {:ok fresh} (registry/engine :structural)))))
