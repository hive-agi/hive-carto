(ns hive-carto.cartography.handlers.multi.timeout-rows-test
  "A parallel op dropped at its timeout reports an error row, never nil."
  (:require [clojure.test :refer [deftest is]]
            [hive-carto.cartography.handlers.multi.op :as op]
            [hive-carto.cartography.handlers.multi.schema :as schema]
            [hive-carto.cartography.handlers.multi.strategy :as strategy]
            [malli.core :as m]))

(deftest nil-rows-become-error-rows
  (let [ops  [{:canonical "carto_detect"} {:canonical "read-form"}]
        rows (strategy/fill-timed-out [nil {:i 1 :command "read-form" :ok? true}]
                                      ops 5000)]
    (is (= {:i 0 :command "carto_detect" :ok? false :ms 5000}
           (dissoc (first rows) :error)))
    (is (re-find #"carto_detect did not finish within 5000 ms" (:error (first rows))))
    (is (= {:i 1 :command "read-form" :ok? true} (second rows)))
    (is (every? #(m/validate schema/OpRow %) rows))))

(deftest batch-control-keys-do-not-leak-into-ops
  (is (contains? op/control-keys :concurrency))
  (is (contains? op/control-keys :op-timeout-ms)))
