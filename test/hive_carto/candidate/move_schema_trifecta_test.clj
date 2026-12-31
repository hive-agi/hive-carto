(ns hive-carto.candidate.move-schema-trifecta-test
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.candidate.action-source :as action-source]
            [hive-carto.candidate.meter :as meter]
            [hive-carto.candidate.move :as move]
            [hive-schemas.test :as schemas-test]
            [malli.core :as m]))

;; hive-schemas.test derives mutants only from a schema's REQUIRED MAP ENTRIES
;; (`required-entries`: a :map's non-optional keys; for an :or/:multi, the keys
;; required in EVERY branch, minus the dispatch key). Two shapes here have none
;; by construction, not by permissiveness:
;;   - :map-of  — an origin has no mandatory key at all.
;;   - a disjoint tagged union — its branches share only the dispatch key.
;; Those carry `:mutation false` and the teeth they would have had are asserted
;; directly below: per-BRANCH trifectas (each branch is a closed :map, so the
;; lever does derive mutants) plus explicit negative deftests.

(schemas-test/deftrifecta-from-schema candidate-move-value
  clojure.core/identity
  {:in move/CandidateMove
   :out move/CandidateMove
   :rel =
   :mutation true
   :num-tests 60})

(schemas-test/deftrifecta-from-schema move-origin-value
  clojure.core/identity
  {:in move/MoveOrigin
   :out move/MoveOrigin
   :rel =
   :mutation false
   :num-tests 60})

(def ^:private a-digest
  "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855")

(deftest a-world-bearing-origin-is-structurally-unrepresentable
  (testing "no key may sit in a sealed namespace"
    (doseq [k [:world/id :world/hash :snapshot/hash :snapshot/kind
               :projection/basis-hash]]
      (is (false? (m/validate move/MoveOrigin {k "x"}))
          (str k " must not be a legal origin key"))
      (is (false? (m/validate move/MoveOrigin {:finding/qn "demo/f" k "x"}))
          (str k " must not be legal alongside honest provenance"))))
  (testing "no scalar may be a bare 64-hex digest, anywhere a scalar goes"
    (is (false? (m/validate move/MoveOrigin {:finding/hash a-digest})))
    (is (false? (m/validate move/MoveOrigin {:finding/hashes [a-digest]})))
    (is (false? (m/validate move/MoveOrigin {:finding/hashes #{a-digest}}))))
  (testing "no nested map, so a sealed reference cannot ride one level down"
    (is (false? (m/validate move/MoveOrigin {:finding/nested {:a 1}})))
    (is (false? (m/validate move/MoveOrigin {:finding/nested [{:a 1}]}))))
  (testing "an unqualified key is refused"
    (is (false? (m/validate move/MoveOrigin {:kind :architecture/move}))))
  (testing "POSITIVE CONTROL — real provenance still validates"
    (is (true? (m/validate move/MoveOrigin
                           {:finding/kind :architecture/move
                            :finding/qn "demo/f"
                            :finding/to-file "src/demo/target.clj"
                            :finding/line 12
                            :finding/weight 0.5
                            :finding/rooted? true
                            :finding/tags #{:cheap}
                            :finding/path ["a" "b"]})))))

(schemas-test/deftrifecta-from-schema predicted-delta-value
  clojure.core/identity
  {:in move/PredictedDelta
   :out move/PredictedDelta
   :rel =
   :mutation true
   :num-tests 60})

(schemas-test/deftrifecta-from-schema predicted-metric-value
  clojure.core/identity
  {:in move/PredictedMetric
   :out move/PredictedMetric
   :rel =
   :mutation false
   :num-tests 60})

(schemas-test/deftrifecta-from-schema estimated-metric-value
  clojure.core/identity
  {:in move/EstimatedMetric
   :out move/EstimatedMetric
   :rel =
   :mutation true
   :num-tests 60})

(schemas-test/deftrifecta-from-schema abstaining-metric-value
  clojure.core/identity
  {:in move/AbstainingMetric
   :out move/AbstainingMetric
   :rel =
   :mutation true
   :num-tests 60})

(deftest a-prediction-branch-cannot-borrow-the-other-branch-s-slots
  (testing "an estimate carries no abstention reason"
    (is (false? (m/validate move/PredictedMetric
                            {:predicted/status :estimated
                             :predicted/value 1.0
                             :predicted/basis :static-plan
                             :predicted/reason :requires-observation}))))
  (testing "an abstention has NO value slot, so it can never be read as zero"
    (is (false? (m/validate move/PredictedMetric
                            {:predicted/status :abstain
                             :predicted/reason :requires-observation
                             :predicted/value 0}))))
  (testing "an unknown status dispatches nowhere"
    (is (false? (m/validate move/PredictedMetric
                            {:predicted/status :guessed
                             :predicted/value 1.0
                             :predicted/basis :static-plan})))
    (is (false? (m/validate move/PredictedMetric
                            {:predicted/value 1.0
                             :predicted/basis :static-plan}))))
  (testing "basis is a closed enum — an estimate must name a real basis"
    (is (false? (m/validate move/PredictedMetric
                            {:predicted/status :estimated
                             :predicted/value 1.0
                             :predicted/basis :vibes}))))
  (testing "POSITIVE CONTROLS"
    (is (true? (m/validate move/PredictedMetric (move/estimated 1.0 :static-plan))))
    (is (true? (m/validate move/PredictedMetric (move/abstain :requires-observation))))))

(schemas-test/deftrifecta-from-schema meter-reading-value
  clojure.core/identity
  {:in meter/MeterReading
   :out meter/MeterReading
   :rel =
   :mutation false
   :num-tests 60})

(schemas-test/deftrifecta-from-schema measured-reading-value
  clojure.core/identity
  {:in meter/MeasuredReading
   :out meter/MeasuredReading
   :rel =
   :mutation true
   :num-tests 60})

(schemas-test/deftrifecta-from-schema abstaining-reading-value
  clojure.core/identity
  {:in meter/AbstainingReading
   :out meter/AbstainingReading
   :rel =
   :mutation true
   :num-tests 60})

(deftest only-a-measured-zero-can-carry-the-zero-materialization-claim
  (testing "a count is a count"
    (is (false? (m/validate meter/MeterReading
                            {:meter/status :measured :meter/value -1})))
    (is (false? (m/validate meter/MeterReading
                            {:meter/status :measured :meter/value 1.5})))
    (is (false? (m/validate meter/MeterReading {:meter/status :measured}))))
  (testing "a reading branch cannot borrow the other branch's slots"
    (is (false? (m/validate meter/MeterReading
                            {:meter/status :measured
                             :meter/value 0
                             :meter/reason :meter/unwired})))
    (is (false? (m/validate meter/MeterReading
                            {:meter/status :abstain
                             :meter/reason :meter/unwired
                             :meter/value 0}))))
  (testing "an unknown status dispatches nowhere"
    (is (false? (m/validate meter/MeterReading
                            {:meter/status :guessed :meter/value 0}))))
  (testing "an abstention is never proof of zero — the count is ASSERTED"
    (is (false? (m/validate meter/ZeroMaterializations meter/unwired)))
    (is (false? (m/validate meter/ZeroMaterializations
                            (meter/abstaining :meter/unwired))))
    (is (false? (m/validate meter/ZeroMaterializations (meter/measured 1))))
    (is (true? (m/validate meter/ZeroMaterializations (meter/measured 0))))))

(schemas-test/deftrifecta-from-schema truncations-value
  clojure.core/identity
  {:in action-source/Truncations
   :out action-source/Truncations
   :rel =
   :mutation true
   :num-tests 40})
