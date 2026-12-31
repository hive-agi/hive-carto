(ns hive-carto.cartography.detectors.scheduler-gate-test
  "The expensive cron sweeps a scope only when its detector corpus version
   moved since the last expensive sweep. Measured 2026-09-06: 13 scopes at
   version \"1\" had been swept 186 times because the 10-min detector TTL
   was shorter than the 15-min cron period, so every tick was a miss."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-cache.events :as cev]
            [hive-carto.cartography.detectors.core :as det]
            [hive-carto.cartography.detectors.scheduler :as sched]))

(def ^:private probe-key :scheduler-gate-probe)

(defn- register-probe! [counter]
  (det/register! probe-key
                 {:name        (name probe-key)
                  :description "scheduler-gate probe"
                  :run-fn      (fn [_] (swap! counter inc) [])}))

(defn- await-pred [pred timeout-ms]
  (let [deadline (+ (System/currentTimeMillis) timeout-ms)]
    (loop []
      (cond (pred) true
            (> (System/currentTimeMillis) deadline) false
            :else (do (Thread/sleep 25) (recur))))))

(defn- with-clean-scheduler* [f]
  (sched/stop!)
  (try
    (sched/start! {:expensive-period-ms 3600000
                   :scopes              #{}
                   :max-concurrency     1
                   :queue-capacity      8})
    (f)
    (finally
      (sched/stop!))))

(use-fixtures :each with-clean-scheduler*)

(deftest scope-dirty-is-pure
  (testing "never swept => dirty"
    (is (sched/scope-dirty? {} "s" "1")))
  (testing "swept at the current version => clean"
    (is (not (sched/scope-dirty? {"s" "1"} "s" "1"))))
  (testing "version moved => dirty"
    (is (sched/scope-dirty? {"s" "1"} "s" "2")))
  (testing "version is normalised through str (the corpus counter is a string)"
    (is (not (sched/scope-dirty? {"s" "1"} "s" 1)))))

(deftest expensive-sweep-records-the-swept-version
  (let [counter (atom 0)
        scope   (str "gate-" (random-uuid))]
    (register-probe! counter)
    ;; detector-tier is called with more than the key in places; accept any
    ;; extra args and classify only the probe as expensive.
    (with-redefs [hive-cache.config/detector-tier
                  (fn [k & _] (if (= k probe-key) :expensive :cheap))]
      (try
        (sched/trigger-now! :expensive scope)
        (is (await-pred #(pos? @counter) 2000) "probe fires on the first sweep")
        (is (= (str (cev/current-detector-version scope))
               (get (:swept (sched/status)) scope))
            "the sweep stamps the scope with its corpus version")
        (testing "an unchanged scope is not swept again by the cron"
          (let [before @counter]
            (swap! @#'sched/state update :scopes conj scope)
            (#'sched/cron-tick)
            (Thread/sleep 200)
            (is (= before @counter))))
        (testing "a rescan (version bump) makes the scope dirty again"
          (let [before @counter]
            (cev/invalidate-detector-scope! scope)
            (#'sched/cron-tick)
            (is (await-pred #(> @counter before) 2000))))
        (finally
          (det/unregister! probe-key))))))

(deftest checkout-detectors-are-not-submitted-for-cache-prewarming
  (let [checkout-key ::checkout-probe]
    (register-probe! (atom 0))
    (det/register! checkout-key {:input-source :checkout :run-fn (constantly [])})
    (try
      (with-redefs [hive-cache.config/detector-tier (constantly :cheap)]
        (let [keys (set (#'sched/detectors-of-tier :cheap))]
          (is (contains? keys probe-key))
          (is (not (contains? keys checkout-key)))))
      (finally
        (det/unregister! checkout-key)
        (det/unregister! probe-key)))))
