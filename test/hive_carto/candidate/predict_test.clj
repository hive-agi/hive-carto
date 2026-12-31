(ns hive-carto.candidate.predict-test
  "Cold proofs that prediction is honest and CANNOT observe."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.candidate.action-source :as action-source]
            [hive-carto.candidate.move :as move]
            [hive-carto.candidate.predict :as predict]
            [hive-dsl.result :as r]))

(def ^:private an-action
  {:adt/type :Action :adt/variant :action/make-pure :qn "demo.absent/gone"})

(defn- dependency-names
  "Every namespace `ns-sym` can reach by alias or by refer."
  [ns-sym]
  (require ns-sym)
  (let [n (find-ns ns-sym)]
    (into (set (map (comp ns-name val) (ns-aliases n)))
          (map (comp ns-name :ns meta val))
          (ns-refers n))))

(deftest prediction-has-no-route-to-the-territory
  (testing "the ONE edit that would defeat criterion 1 is not expressible here"
    (let [deps (dependency-names 'hive-carto.candidate.predict)]
      (is (not (contains? deps 'hive-carto.candidate.observe))
          "a predictor that could observe would make enumeration cost a seal")
      (is (not (contains? deps 'hive-carto.candidate.overlay))
          "nor may it reach the materialization port directly")
      (testing "and it really does reach the planner, so this is not vacuous"
        (is (contains? deps 'hive-carto.artisan.action-algebra.core))
        (is (contains? deps 'hive-carto.artisan.action-algebra.resolve-ctx))))))

(deftest an-unplannable-action-is-refused-before-the-budget
  (let [predictor (predict/static-plan-predictor
                   "static-plan" "predict-test" [:migration-cost])
        result (action-source/predict-delta predictor an-action)]
    (is (r/err? result))
    (is (contains? #{:enumeration/unplannable-action
                     :enumeration/plan-without-patch
                     :enumeration/plan-threw}
                   (:error result))
        "the same three keywords the deleted observing closure used")))

(deftest the-default-predictor-abstains-rather-than-guessing
  (let [predictor (predict/abstaining-predictor
                   "abstaining" [:cut-edge-count :coupling])
        result (action-source/predict-delta predictor an-action)]
    (is (r/ok? result))
    (let [delta (:ok result)]
      (is (= #{:cut-edge-count :coupling} (:delta/unpredicted delta))
          "the metrics left silent are NAMED, not merely absent")
      (is (every? #(= :abstain (:predicted/status %))
                  (vals (:delta/metrics delta))))
      (testing "an abstention carries no number to be mistaken for a score"
        (is (not-any? #(contains? % :predicted/value)
                      (vals (:delta/metrics delta))))))))

(deftest a-prediction-can-never-be-presented-as-proof
  (let [delta (:ok (action-source/predict-delta
                    (predict/abstaining-predictor "abstaining" [:coupling])
                    an-action))]
    (is (= :prediction (:delta/authority delta)))
    (is (false? (:delta/proof? delta)))
    (is (move/world-free? delta))))

(deftest plan-estimates-report-only-what-the-plan-states-for-itself
  (let [verdict {:consequence {:op-count 3
                               :files-touched #{"a.clj" "b.clj"}
                               :executable? true}
                 :conformal-delta {:impact #{"demo/x" "demo/y" "demo/z"}}}
        estimates (predict/plan-estimates verdict)]
    (is (= 3 (get-in estimates [:migration-cost :predicted/value])))
    (is (= 2 (get-in estimates [:touched-files :predicted/value])))
    (is (= 3 (get-in estimates [:blast-radius :predicted/value])))
    (is (every? #(= :static-plan (:predicted/basis %)) (vals estimates)))
    (testing "a plan that states nothing estimates nothing"
      (is (empty? (predict/plan-estimates {}))))))

(deftest a-composite-predictor-extends-by-registration
  (let [only-cost (:ok (action-source/fn-move-predictor
                        "only-cost"
                        (fn [_]
                          (move/predicted-delta
                           "only-cost"
                           {:migration-cost (move/estimated 2 :rule-prior)}
                           #{}))))
        composite (:ok (predict/composite-predictor
                        "composite" [only-cost] [:migration-cost :coupling]))
        delta (:ok (action-source/predict-delta composite an-action))]
    (is (= 2 (get-in delta [:delta/metrics :migration-cost :predicted/value])))
    (is (= #{:coupling} (:delta/unpredicted delta))
        "what no registered predictor claimed is named and abstains"))
  (testing "duplicate ids are a configuration error, never last-write-wins"
    (let [p (:ok (action-source/fn-move-predictor "dup" (constantly nil)))]
      (is (= :predict/duplicate-predictor-id
             (:error (predict/predictor-registry [p p]))))))
  (testing "a non-predictor is refused rather than skipped"
    (is (= :predict/invalid-predictor
           (:error (predict/predictor-registry [:not-a-predictor]))))))
