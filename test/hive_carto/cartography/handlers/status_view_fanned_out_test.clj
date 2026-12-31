(ns hive-carto.cartography.handlers.status-view-fanned-out-test
  "Schema-driven coverage for status-view/render-fanned-out: property +
   mutation facets synthesized from the status-schema value objects, plus
   plain deftests for the fixed cases a schema cannot state."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.handlers.status-schema :as ss]
            [hive-carto.cartography.handlers.status-view :as sv]
            [hive-schemas.test :as st]))

(st/deftrifecta-from-schema render-fanned-out
  hive-carto.cartography.handlers.status-view/render-fanned-out
  {:in  ss/FannedOutInput
   :out ss/FannedOutView
   :rel (fn [in out]
          (and (= (:project-id in) (:scope out))
               (= (count (:children in)) (:children-total out))
               (= (:child-views in) (:children out))
               (= (count (:child-views in))
                  (reduce + 0 (vals (:children-summary out))))
               (str/starts-with? (:message out) "fanned-out:")
               (= (contains? out :elapsed-ms)
                  (some? (:scheduled-at in)))))
   :num-tests 100})

(deftest empty-fanout-renders-total-zero
  (testing "no children -> zero totals, no progress keys, no elapsed"
    (let [out (sv/render-fanned-out {:project-id "ws" :children []
                                     :child-views [] :now-ms 1000})]
      (is (= 0 (:children-total out)))
      (is (= {} (:children-summary out)))
      (is (not (contains? out :elapsed-ms)))
      (is (not (contains? out :progress-pct)))
      (is (= "fanned-out: 0/0 done, 0 running, 0 scheduled" (:message out))))))

(deftest error-count-appears-in-message
  (testing "errored children surface in the roll-up message"
    (let [out (sv/render-fanned-out
               {:project-id "ws" :children ["a" "b"]
                :child-views [{:scope "a" :status "error"}
                              {:scope "b" :status "done"}]
                :now-ms 1000})]
      (is (str/includes? (:message out) "1 error"))
      (is (= {:error 1 :done 1} (:children-summary out))))))

(deftest progress-aggregates-across-children
  (testing "file counters sum across children; pct floors"
    (let [out (sv/render-fanned-out
               {:project-id "ws" :children ["a" "b"]
                :child-views [{:scope "a" :status "running" :files-seen 5 :files-total 10}
                              {:scope "b" :status "running" :files-seen 1 :files-total 3}]
                :now-ms 1000})]
      (is (= 6 (:files-seen out)))
      (is (= 13 (:files-total out)))
      (is (= 46 (:progress-pct out)))))
  (testing "elapsed-ms = now - scheduled-at"
    (let [out (sv/render-fanned-out {:project-id "ws" :children []
                                     :child-views [] :now-ms 5000
                                     :scheduled-at 2000})]
      (is (= 3000 (:elapsed-ms out))))))
