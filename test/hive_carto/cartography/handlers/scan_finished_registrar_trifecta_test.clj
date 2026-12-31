(ns hive-carto.cartography.handlers.scan-finished-registrar-trifecta-test
  "Scan completion has two distinct registrar ids so cache invalidation and
   detector sweeps both receive the same payload."
  (:require [clojure.test :refer [deftest is]]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive.events :as ev]
            [hive-cache.events :as cache-events]
            [hive-carto.cartography.detectors.scheduler :as scheduler]
            [hive-carto.cartography.handlers.scan-run :as scan-run]))

(defn event-ids
  "Project the two scan completion event ids for a payload."
  [payload]
  (mapv first (scan-run/scan-finished-events payload)))

(def ^:private cases
  {:scope {:project-id "one"}
   :empty {}
   :nil nil})

#_{:clj-kondo/ignore [:unresolved-symbol]}
(deftrifecta distinct-scan-registrars
  hive-carto.cartography.handlers.scan-finished-registrar-trifecta-test/event-ids
  {:golden-path "test/golden/cartography/scan-finished-registrars.edn"
   :cases cases
   :gen (gen/map gen/keyword gen/string-alphanumeric)
   :pred (fn [ids] (= [:carto/scan-finished :carto/detector-sweep-requested] ids))
   :property-type :pred
   :num-tests 50
   :mutations [["overwritten-cache" (fn [_] [:carto/detector-sweep-requested])]
               ["same-id-twice" (fn [_] [:carto/scan-finished :carto/scan-finished])]]})

(deftest scan-event-delivers-both-handlers
  (let [scope (str "scan-registrars-" (random-uuid))
        before (cache-events/current-detector-version scope)]
    (scheduler/stop!)
    (try
      (cache-events/register-handlers!)
      (scheduler/start! {:expensive-period-ms 3600000})
      (is (ev/event-registered? :carto/scan-finished))
      (is (ev/event-registered? :carto/detector-sweep-requested))
      (doseq [event (scan-run/scan-finished-events {:project-id scope})]
        (ev/dispatch-sync event))
      (is (not= before (cache-events/current-detector-version scope))
          "cache handler bumps detector corpus version")
      (is (contains? (:scopes (scheduler/status)) scope)
          "scheduler handler receives sweep request")
      (finally (scheduler/stop!)))))
