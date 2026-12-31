(ns hive-carto.candidate.chaining-test
  "A second edge may only depart from the world the path already reached."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.candidate.certified-action :as certified]
            [hive-carto.candidate.chaining :as chaining]
            [hive-carto.candidate.fixtures :as fixtures]
            [hive-carto.candidate.pareto :as pareto]
            [hive-dsl.result :as r]))

(def ^:private metric-source (fixtures/snapshot-ref :carto "e"))

(def ^:private world-a (fixtures/sealed-world "a"))
(def ^:private world-b (fixtures/sealed-world "b"))
(def ^:private world-c (fixtures/sealed-world "c"))
(def ^:private world-d (fixtures/sealed-world "d"))

(def ^:private proven-structural
  {:tier :structural
   :verdict :proven
   :obligations #{}
   :anchors #{"demo/f"}
   :evidence {:statuses {:structural :ok}}})

(defn- objectives [cut reach]
  {:cut-edge-count {:metric/value cut
                    :metric/source metric-source
                    :metric/status :measured}
   :transitive-reach {:metric/value reach
                      :metric/source metric-source
                      :metric/status :measured}})

(def ^:private baseline (objectives 10 10))

(def ^:private predicted (objectives 4 7))

(defn- edge!
  [source target qn]
  (:ok
   (certified/admit
    {:plan-result
     (r/ok {:action {:adt/type :Action
                     :adt/variant :action/move-form
                     :qn qn
                     :to-file "demo/target.clj"}
            :law {:ok? true :violations [] :blocking []}
            :patch {:adt/type :CartoPatch
                    :adt/variant :patch/replace-form
                    :qn qn
                    :new-body "(defn f [] :moved)"}
            :patch-status :compiled
            :consequence {:executable? true
                          :op-count 1
                          :files-touched #{"demo.clj"}}
            :reversible? true})
     :certificate proven-structural
     :behavior {:verdict :not-required :required? false}
     :required-tier :structural
     :source-world source
     :target-world target})))

(def ^:private edge-ab (edge! world-a world-b "demo/one"))
(def ^:private edge-bc (edge! world-b world-c "demo/two"))
(def ^:private edge-bd (edge! world-b world-d "demo/three"))
(def ^:private edge-ac (edge! world-a world-c "demo/four"))
(def ^:private edge-b-repeat (edge! world-b world-d "demo/one"))

(def ^:private layout-value {:preview/partition-id "layout-1"})

(def ^:private parent
  (:ok
   (pareto/make-candidate-path
    {:source world-a
     :target world-b
     :edges [edge-ab]
     :baseline baseline
     :objectives predicted
     :migration-cost 3
     :value layout-value}))) 

(deftest a-second-edge-extends-the-path-without-moving-the-prediction
  (let [result (chaining/extend-path parent edge-bc)
        child (:ok result)]
    (is (r/ok? result) (pr-str result))
    (testing "the chain grew by exactly one edge, in order"
      (is (= [edge-ab edge-bc] (:path/edges child)))
      (is (= (:world/hash world-a)
             (get-in child [:path/source :world/hash])))
      (is (= (:world/hash world-c)
             (get-in child [:path/target :world/hash]))))
    (testing "the layout's prediction is inherited, not recomputed"
      (is (= (:path/baseline parent) (:path/baseline child)))
      (is (= (:path/migration-cost parent) (:path/migration-cost child)))
      (is (= layout-value (:path/value child)))
      (is (= (into {} (map (fn [[k v]] [k (:metric/value v)])) predicted)
             (into {} (map (fn [[k v]] [k (:metric/value v)]))
                   (:path/objectives child)))))
    (testing "metrics are rebound to the world they are now claimed of"
      (is (= (:world/carto world-c)
             (get-in child [:path/objectives :cut-edge-count
                            :metric/source]))))
    (testing "the child is a valid, hash-bound candidate path"
      (is (pareto/candidate-path? child))
      (is (not= (:path/id parent) (:path/id child))))))

(deftest an-edge-from-any-other-world-is-refused
  (testing "an edge departing from the ORIGINAL world cannot extend"
    (is (= :chaining/edge-not-from-path-target
           (chaining/discontinuity parent edge-ac)))
    (is (= :chaining/edge-not-from-path-target
           (:error (chaining/extend-path parent edge-ac)))))
  (testing "acting twice on the same qn is refused"
    (is (= :chaining/qn-already-acted-on
           (chaining/discontinuity parent edge-b-repeat))))
  (testing "an uncertified value is never an edge"
    (is (= :chaining/uncertified-edge
           (chaining/discontinuity parent {:edge/id "not-an-edge"})))))

(deftest a-refused-extension-stays-in-the-batch-as-a-typed-rejection
  (let [batch (chaining/expansion-batch parent [edge-bc edge-ac edge-bd])]
    (is (= 2 (count (:expansion/accepted batch))))
    (is (= 1 (count (:expansion/rejected batch))))
    (let [rejection (first (:expansion/rejected batch))]
      (is (= :chaining (:rejection/stage rejection)))
      (is (= :chaining/edge-not-from-path-target
             (:rejection/error rejection)))
      (is (= (:path/id parent) (:rejection/path-id rejection))))))

(deftest the-expander-drives-a-real-two-edge-search
  (let [source (:ok (chaining/fn-next-edge-source
                     (fn [path]
                       (r/ok (if (= 1 (count (:path/edges path)))
                               [edge-bc edge-bd]
                               [])))))
        expand (:ok (chaining/path-expander source))
        report (:ok (pareto/search-candidate-paths
                     [parent] expand
                     {:objective-keys [:cut-edge-count :transitive-reach]
                      :beam-width 8
                      :max-depth 4
                      :max-explored 32
                      :max-results 8
                      :max-path-length 4
                      :max-migration-cost 16}))
        lengths (into #{} (map #(count (:path/edges %)))
                      (:path-search/results report))]
    (is (contains? lengths 2) (pr-str report))
    (is (empty? (:path-search/rejected report)))
    (is (every? #(every? certified/certified-action? (:path/edges %))
                (:path-search/results report)))
    (testing "the search terminates and claims only bounded optimality"
      (is (true? (get-in report [:path-search/checked-domain :exhausted?])))
      (is (= :bounded
             (get-in report [:path-search/assurance :optimality]))))))

(deftest an-edge-source-that-misbehaves-never-fabricates-a-path
  (doseq [[label edges-fn expected]
          [["threw" (fn [_] (throw (ex-info "boom" {})))
            :chaining/edge-source-threw]
           ["returned a non-Result" (fn [_] [:not :a :result])
            :chaining/non-result-edge-source]
           ["returned a non-sequence" (fn [_] (r/ok :nope))
            :chaining/non-sequential-edges]]]
    (testing label
      (let [source (:ok (chaining/fn-next-edge-source edges-fn))
            expand (:ok (chaining/path-expander source))]
        (is (= expected (:error (expand parent))))))))

(deftest the-expander-refuses-a-source-that-is-not-one
  (is (= :chaining/invalid-edge-source
         (:error (chaining/path-expander :not-a-source))))
  (testing "a value that cannot be invoked at all is refused up front"
    (is (= :chaining/invalid-edge-source
           (:error (chaining/fn-next-edge-source 42)))))
  (testing "an invocable non-function still cannot fabricate a path"
    (let [source (:ok (chaining/fn-next-edge-source :invocable-keyword))
          expand (:ok (chaining/path-expander source))]
      (is (= :chaining/non-result-edge-source (:error (expand parent)))))))
