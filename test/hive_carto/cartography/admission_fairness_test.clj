(ns hive-carto.cartography.admission-fairness-test
  "hive-mcp / hive-git quality reports: parallel heavy calls on one scope held
   4/4 heavy permits and starved every other scope's detectors. A lane may cap
   the permits one scope holds, and a refusal names who is queued."
  (:require [clojure.test :refer [deftest testing is use-fixtures]]
            [hive-carto.cartography.admission :as adm]))

(use-fixtures :each
  (fn [t]
    (adm/configure! {:heavy {:permits 3 :max-waiting 4 :wait-ms 300 :per-scope-max 2}})
    (try (t) (finally (adm/configure!)))))

(defn- admit [scope] (adm/admit! :heavy {:command "carto_detect" :scope scope}))

(deftest scope-capped-is-pure
  (let [cfg {:per-scope-max 2}
        occ [{:scope "a"} {:scope "a"} {:scope "b"}]]
    (is (true?  (adm/scope-capped? cfg occ "a")))
    (is (false? (adm/scope-capped? cfg occ "b")))
    (is (false? (adm/scope-capped? cfg occ nil)) "a call with no scope is never capped")
    (is (false? (adm/scope-capped? {} occ "a")) "no cap configured")))

(deftest one-scope-cannot-take-the-last-permit
  (let [a1 (admit "hive-mcp")
        a2 (admit "hive-mcp")]
    (is (:release a1))
    (is (:release a2))
    (testing "a third call of the same scope is turned away though a permit is free"
      (let [a3 (admit "hive-mcp")]
        (is (= :wait-timeout (:rejected a3)))
        (is (= "hive-mcp" (:scope-capped a3)))
        (is (= 2 (:running a3)))))
    (testing "another scope takes the free permit"
      (let [b (admit "hive-git")]
        (is (:release b))
        (is (nil? (:rejected b)))
        ((:release b))))
    ((:release a1))
    ((:release a2))))

(deftest a-capped-waiter-proceeds-once-its-scope-drops-under-the-cap
  (let [a1 (admit "s")
        a2 (admit "s")
        waiter (future (admit "s"))]
    (Thread/sleep 60)
    ((:release a1))
    (is (:release (deref waiter 2000 nil)) "released share admits the waiter")
    ((:release a2))))

(deftest queued-calls-are-visible-while-they-wait
  (let [a1 (admit "x") a2 (admit "x")
        b  (admit "y")
        waiter (future (adm/admit! :heavy {:command "smell-digest" :scope "z" :caller "ling-1"}))]
    (Thread/sleep 80)
    (let [q (get-in (adm/snapshot) [:heavy :queued])]
      (is (= 1 (count q)))
      (is (= {:command "smell-digest" :scope "z" :caller "ling-1"}
             (select-keys (first q) [:command :scope :caller])))
      (is (pos? (:waiting-ms (first q)))))
    (testing "a rejection message names the queue"
      (let [msg (adm/rejection-message
                 "structural-grep"
                 {:rejected :wait-timeout :lane :heavy :running 3 :waiting 1 :permits 3
                  :retry-after-ms 1000 :waited-ms 300 :occupants []
                  :queued [{:command "smell-digest" :scope "z" :waiting-ms 4000}]})]
        (is (re-find #"Queued: smell-digest on z" msg))))
    ((:release b))
    (is (:release (deref waiter 2000 nil)))
    (is (empty? (get-in (adm/snapshot) [:heavy :queued])) "the queue empties once admitted")
    ((:release a1)) ((:release a2))))

(deftest the-default-heavy-lane-caps-a-scope-below-its-permits
  (let [{:keys [permits per-scope-max]} (:heavy adm/default-lanes)]
    (is (< per-scope-max permits))))
