(ns hive-carto.candidate.pareto-path-test
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.candidate.certified-action :as certified]
            [hive-carto.candidate.fixtures :as fixtures]
            [hive-carto.candidate.pareto :as pareto]
            [hive-dsl.result :as r]))

(def metric-source (fixtures/snapshot-ref :carto "e"))
(def world-a (fixtures/sealed-world "a"))
(def world-b (fixtures/sealed-world "b"))
(def world-c (fixtures/sealed-world "c"))
(def world-d (fixtures/sealed-world "d"))

(def proven-structural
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

(def baseline (objectives 10 10))

(defn- edge! [source target qn]
  (let [action {:adt/type :Action
                :adt/variant :action/make-pure
                :qn qn}
        patch {:adt/type :CartoPatch
               :adt/variant :patch/replace-form
               :qn qn
               :new-body "(defn f [] :pure)"}
        result
        (certified/admit
         {:plan-result
          (r/ok {:action action
                 :law {:ok? true :violations [] :blocking []}
                 :patch patch
                 :patch-status :compiled
                 :consequence {:executable? true
                               :op-count 1
                               :files-touched #{"demo.clj"}}
                 :reversible? true})
          :certificate proven-structural
          :behavior {:verdict :not-required :required? false}
          :required-tier :structural
          :source-world source
          :target-world target})]
    (:ok result)))

(def edge-ab (edge! world-a world-b "demo/ab"))
(def edge-ac (edge! world-a world-c "demo/ac"))
(def edge-bd (edge! world-b world-d "demo/bd"))

(defn- path!
  [name target edges objective migration]
  (:ok
   (pareto/make-candidate-path
    {:source world-a
     :target target
     :edges edges
     :baseline baseline
     :objectives objective
     :migration-cost migration
     :value {:candidate/name name}})))

(def root-path (path! :root world-a [] baseline 0))
(def path-ab (path! :ab world-b [edge-ab] (objectives 5 8) 1))
(def path-ac (path! :ac world-c [edge-ac] (objectives 7 5) 1))
(def path-abd
  (path! :abd world-d [edge-ab edge-bd] (objectives 4 7) 2))

(def options
  {:objective-keys [:cut-edge-count :transitive-reach]
   :beam-width 16
   :max-depth 4
   :max-explored 32
   :max-results 16
   :max-path-length 4
   :max-migration-cost 16})

(defn- expansion [path]
  (r/ok
   {:expansion/accepted
    (case (get-in path [:path/value :candidate/name])
      :root [path-ac path-ab]
      :ab [path-abd]
      [])
    :expansion/rejected []}))

(deftest certified-path-search-is-deterministic-and-nondominated
  (let [a (pareto/search-candidate-paths [root-path] expansion options)
        b (pareto/search-candidate-paths [root-path] expansion options)
        report (:ok a)
        results (:path-search/results report)]
    (is (r/ok? a) (pr-str a))
    (is (= a b))
    (is (= :bounded
           (get-in report [:path-search/assurance :optimality])))
    (is (true? (get-in report
                       [:path-search/checked-domain :exhausted?])))
    (is (empty? (:path-search/rejected report)))
    (is (= #{:ac :abd}
           (into #{} (map #(get-in % [:path/value :candidate/name]))
                 results)))
    (is (= {:cut-edge-count -6
            :transitive-reach -3}
           (:path/delta path-abd)))
    (is (= 2 (count (:path/edges path-abd))))
    (is (every? certified/certified-action?
                (:path/edges path-abd)))
    (is (every? :edge/reversible? (:path/edges path-abd)))))

(deftest migration-and-path-budgets-produce-typed-rejections
  (doseq [[option value expected]
          [[:max-migration-cost 1
            :pareto-path/migration-cost-exhausted]
           [:max-path-length 1
            :pareto-path/path-length-exhausted]]]
    (testing (name option)
      (let [report
            (:ok
             (pareto/search-candidate-paths
              [root-path] expansion (assoc options option value)))]
        (is (= expected
               (:rejection/error
                (first
                 (filter #(= :budget (:rejection/stage %))
                         (:path-search/rejected report))))))
        (is (= :bounded
               (get-in report
                       [:path-search/assurance :optimality])))))))

(deftest constructor-refuses-empty-and-discontinuous-transitions
  (is (= :pareto-path/empty-transition
         (:error
          (pareto/make-candidate-path
           {:source world-a
            :target world-b
            :edges []
            :baseline baseline
            :objectives baseline}))))
  (is (= :pareto-path/discontinuous
         (:error
          (pareto/make-candidate-path
           {:source world-a
            :target world-d
            :edges [edge-ac edge-bd]
            :baseline baseline
            :objectives (objectives 1 1)
            :migration-cost 2})))))

(deftest invalid-extension-and-expansion-failure-remain-honest
  (let [invalid-extension
        (:ok
         (pareto/search-candidate-paths
          [root-path]
          (fn [_]
            (r/ok {:expansion/accepted [path-abd]
                   :expansion/rejected []}))
          options))
        failed
        (:ok
         (pareto/search-candidate-paths
          [root-path]
          (fn [_]
            (r/err :projection/unavailable {:reason :offline}))
          options))]
    (is (= :pareto-path/not-direct-extension
           (:rejection/error
            (first (:path-search/rejected invalid-extension)))))
    (is (= :projection/unavailable
           (:rejection/error
            (first (:path-search/rejected failed)))))
    (is (= #{:expansion}
           (:path-search/truncation-reasons failed)))
    (is (= :unknown
           (get-in failed [:path-search/assurance :optimality])))
    (is (false? (get-in failed
                        [:path-search/checked-domain :exhausted?])))))
