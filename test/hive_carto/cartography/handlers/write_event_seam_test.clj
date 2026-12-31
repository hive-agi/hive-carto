(ns hive-carto.cartography.handlers.write-event-seam-test
  "The :file/write dispatchers of the structural and transform handlers run
   the write-wiring seam before they use the event core's dispatch-sync.
   an earlier bug report."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.carto-editing.write-seam :as write-seam]
            [hive-carto.cartography.handlers.structural :as structural]
            [hive-carto.cartography.handlers.transform :as transform]))

(defn- counting-ensure
  "A stub ensure that counts its calls and answers :present."
  [calls]
  (fn [] (swap! calls inc) :present))

(def ^:private missing-file "/nonexistent/write-event-seam.clj")

(deftest structural-write-event-runs-the-seam
  (let [calls (atom 0)]
    (binding [write-seam/*ensure-write-wiring* (counting-ensure calls)]
      (@#'structural/dispatch-write-event! missing-file :write-event-seam-test))
    (is (= 1 @calls))))

(deftest transform-write-event-runs-the-seam
  (let [calls (atom 0)]
    (binding [write-seam/*ensure-write-wiring* (counting-ensure calls)]
      (@#'transform/dispatch-write-event! missing-file :write-event-seam-test))
    (is (= 1 @calls))))

(deftest a-throwing-ensure-never-escapes-the-write-event
  (testing "the write already happened; a broken seam is not the caller's error"
    (binding [write-seam/*ensure-write-wiring* (fn [] (throw (ex-info "boom" {})))]
      (is (any? (@#'structural/dispatch-write-event! missing-file :t)))
      (is (any? (@#'transform/dispatch-write-event! missing-file :t))))))
