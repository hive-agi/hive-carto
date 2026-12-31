(ns hive-carto.candidate.move-test
  "Cold proofs for the world-free move value objects."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.candidate.fixtures :as fixtures]
            [hive-carto.candidate.move :as move]
            [hive-contracts.candidate.world :as world]
            [hive-dsl.result :as r]
            [malli.core :as m]))

(defn- action-for
  [qn]
  {:adt/type :Action :adt/variant :action/make-pure :qn qn})

(def ^:private an-action (action-for "demo/f"))

(def ^:private a-delta
  (:ok (move/abstaining-delta "test" [:cut-edge-count :coupling])))

(defn- cost-delta
  [n]
  (:ok (move/predicted-delta
        "test" {:migration-cost (move/estimated n :static-plan)} #{})))

(def ^:private production-finding
  "Exactly the shape composition/move-findings emits."
  {:finding/kind :architecture/move
   :finding/qn "demo/f"
   :finding/to-file "src/demo/target.clj"})

(deftest a-move-carries-no-world-anywhere-in-its-value-or-its-identity
  (let [result (move/make-move "p" an-action a-delta)]
    (is (r/ok? result) (pr-str result))
    (let [mv (:ok result)]
      (is (move/world-free? mv)
          "asserted over the WHOLE value, not over its top-level keys")
      (is (= (world/sha256 ["p" an-action nil]) (:move/id mv))
          "identity is provider + action + origin, and nothing else"))))

(deftest a-world-bearing-origin-is-refused-at-any-depth
  (let [sealed (fixtures/sealed-world "b")]
    (testing "the exact coupling the card deletes cannot come back through origin"
      (is (= :move/world-bearing-origin
             (:error (move/make-move "p" an-action a-delta sealed))))
      (is (= :move/world-bearing-origin
             (:error (move/make-move "p" an-action a-delta
                                    {:fixture/world sealed})))
          "one level down is still a world")
      (is (= :move/world-bearing-origin
             (:error (move/make-move
                      "p" an-action a-delta
                      {:fixture/snapshot (fixtures/snapshot-ref :carto "b")})))
          "a snapshot reference is a world reference"))
    (testing "a bare digest under a harmless key is still a world hash"
      (is (= :move/opaque-hash-origin
             (:error (move/make-move "p" an-action a-delta
                                    {:fixture/hash (:world/hash sealed)})))))
    (testing "an origin that cannot be a flat scalar map is refused outright"
      (is (= :move/invalid-origin
             (:error (move/make-move "p" an-action a-delta
                                    {:finding/nested {:a 1}})))))
    (testing "POSITIVE CONTROLS — the guard refuses worlds, not origins"
      (let [from-finding (move/make-move "p" an-action a-delta
                                        production-finding)
            from-index (move/make-move "p" an-action a-delta {:fixture/idx 0})]
        (is (r/ok? from-finding) (pr-str from-finding))
        (is (r/ok? from-index) (pr-str from-index))
        (is (not= (:move/id (:ok from-finding))
                  (:move/id (:ok from-index)))
            "origin still individuates, so distinct findings are distinct moves")
        (is (not= (:move/id (:ok from-finding))
                  (:move/id (:ok (move/make-move "p" an-action a-delta)))))))))

(deftest world-freedom-is-a-depth-aware-property-of-the-whole-value
  (is (true? (move/world-free? {:finding/kind :architecture/move})))
  (is (false? (move/world-free? (fixtures/sealed-world "b"))))
  (is (false? (move/world-free? {:a {:b (fixtures/sealed-world "b")}}))
      "nested in a map value")
  (is (false? (move/world-free? [{:x [{:world/hash "h"}]}]))
      "nested inside a vector inside a vector")
  (is (false? (move/world-free? #{{:projection/basis-hash "h"}}))
      "nested inside a set")
  (is (true? (move/world-free? {:worldly/thing 1}))
      "a key merely NAMED like a world is not a world"))

(deftest move-identity-never-depends-on-the-prediction
  (let [cheap (:ok (move/make-move "p" an-action (cost-delta 1)))
        dear (:ok (move/make-move "p" an-action (cost-delta 99)))]
    (is (= (:move/id cheap) (:move/id dear))
        "two predictions of one move are one move")))

(deftest a-prediction-cannot-be-read-as-a-measurement
  (is (not (m/validate world/ObjectiveVector (:delta/metrics a-delta)))
      "no :metric/source, so it cannot validate as an ObjectiveVector")
  (is (= :prediction (:delta/authority a-delta)))
  (is (false? (:delta/proof? a-delta))))

(deftest an-abstaining-component-has-no-value-slot
  (let [component (move/abstain :requires-observation)]
    (is (move/metric? component))
    (is (not (contains? component :predicted/value)))
    (testing "an abstention carrying a number is unrepresentable"
      (is (not (move/metric? (assoc component :predicted/value 0)))))))

(deftest an-unscored-or-unactionable-move-is-unrepresentable
  (is (= :move/invalid-delta (:error (move/make-move "p" an-action nil))))
  (is (= :move/invalid-action
         (:error (move/make-move "p" {:not :an-action} a-delta))))
  (is (= :move/invalid-provider-id
         (:error (move/make-move "" an-action a-delta)))))

(deftest ranking-orders-abstentions-last-without-comparing-them
  (let [cheap (:ok (move/make-move "p" (action-for "demo/a") (cost-delta 1)))
        dear (:ok (move/make-move "p" (action-for "demo/b") (cost-delta 9)))
        silent (:ok (move/make-move "p" (action-for "demo/c")
                                   (:ok (move/abstaining-delta
                                         "test" [:migration-cost]))))
        ks [:migration-cost]
        ranked (move/rank-moves ks [silent dear cheap])]
    (is (= [(:move/id cheap) (:move/id dear) (:move/id silent)]
           (mapv :move/id ranked)))
    (is (= ranked (move/rank-moves ks [dear silent cheap]))
        "a total order, so it is reproducible")
    (testing "order is not a verdict — comparability is decided separately"
      (is (= 1 (move/estimate cheap :migration-cost)))
      (is (nil? (move/estimate silent :migration-cost)))
      (is (true? (move/comparable? ks cheap)))
      (is (false? (move/comparable? ks silent)))
      (is (false? (move/comparable? [] cheap))
          "with no objectives nothing is comparable, so nothing may be ranked"))
    (testing "the partition loses no move and keeps each side in rank order"
      (let [{:moves/keys [comparable incomparable]}
            (move/partition-by-comparability ks [silent dear cheap])]
        (is (vector? comparable))
        (is (vector? incomparable))
        (is (= [(:move/id cheap) (:move/id dear)] (mapv :move/id comparable)))
        (is (= [(:move/id silent)] (mapv :move/id incomparable)))
        (is (= (set (map :move/id [silent dear cheap]))
               (set (map :move/id (concat comparable incomparable))))))
      (let [{:moves/keys [comparable incomparable]}
            (move/partition-by-comparability ks [cheap])]
        (is (= [] incomparable) "an empty side is a vector, never nil")
        (is (= 1 (count comparable)))))))
