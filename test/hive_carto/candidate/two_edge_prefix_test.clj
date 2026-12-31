(ns hive-carto.candidate.two-edge-prefix-test
  "Criterion 4: a second edge is enumerated under a PREFIX without paying a
   seal per candidate.

   Six candidate moves are generated from the path's observed target world by
   the REAL finding provider; only the two the budget selects are certified,
   and only those two cost an observation."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.candidate.action-source :as source]
            [hive-carto.candidate.certified-action :as certified]
            [hive-carto.candidate.chaining :as chaining]
            [hive-carto.candidate.fixtures :as fixtures]
            [hive-carto.candidate.meter :as meter]
            [hive-carto.candidate.move :as move]
            [hive-carto.candidate.pareto :as pareto]
            [hive-dsl.result :as r]))

(def ^:private metric-source (fixtures/snapshot-ref :carto "e"))
(def ^:private world-a (fixtures/sealed-world "a"))
(def ^:private world-b (fixtures/sealed-world "b"))

(def ^:private prefix-qns
  (mapv #(str "demo/n" %) (range 6)))

(def ^:private world-for-qn
  (zipmap prefix-qns (mapv fixtures/sealed-world ["c" "d" "e" "f" "0" "1"])))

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

(def ^:private parent
  (:ok
   (pareto/make-candidate-path
    {:source world-a
     :target world-b
     :edges [(edge! world-a world-b "demo/one")]
     :baseline baseline
     :objectives predicted
     :migration-cost 3
     :value {:preview/partition-id "layout-1"}})))

;;; ---------------------------------------------------------------------------
;;; Ports for the prefix enumeration
;;; ---------------------------------------------------------------------------

(defn- default-context
  [_source-world mv]
  (let [qn (get-in mv [:move/action :qn])]
    (r/ok {:source {qn "(defn f [] (io!) 1)"}
           :proposed {qn "(defn f [] 1)"}})))

(defn- proven-evidence [_request _leaf]
  (r/ok {:iso (r/ok {:isomorphic? true})}))

(defn- target-source
  "One observation per certified move — exactly what an overlay would cost."
  [m]
  (source/->FnTargetWorldSource
   (fn [request _patch]
     (meter/record-materialization! m)
     (let [qn (get-in request [:request/move :move/action :qn])]
       (if-let [w (get world-for-qn qn)]
         (r/ok w)
         (r/err :test/unobservable {:qn qn}))))))

(defn- abstaining-predictor []
  (:ok (source/fn-move-predictor
        "prefix" (fn [_] (move/abstaining-delta "prefix" [])))))

(defn- next-edge-source
  "THE seam a live run plugs in: enumerate moves under the prefix, then certify
   only what the budget selects.

   Each enumeration is recorded together with the qns it was OFFERED, so the
   report's own accounting can be checked against what went in."
  [m reports]
  (:ok
   (chaining/fn-next-edge-source
    (fn [path]
      (let [acted (chaining/edge-qns path)
            findings (into []
                           (comp (remove acted)
                                 (map (fn [qn]
                                        {:finding/kind :purity/impure
                                         :finding/qn qn})))
                           prefix-qns)
            registry (source/provider-registry
                      [(source/finding-action-provider
                        "prefix" findings (abstaining-predictor))])]
        (if (r/err? registry)
          registry
          (let [report (source/enumerate-applicable
                        {:registry (:ok registry)
                         :source-world (:path/target path)
                         :context-resolver (source/->FnActionContextResolver
                                            default-context)
                         :evidence-source (source/->FnPatchEvidenceSource
                                           proven-evidence)
                         :behavior-verifier (source/->FnBehaviorVerifier
                                             (constantly nil))
                         :target-world-source (target-source m)
                         :materialization-meter m
                         :max-proposals 2})]
            (if (r/err? report)
              report
              (do (swap! reports conj
                         {:offered (mapv :finding/qn findings)
                          :report (:ok report)})
                  (r/ok (:enumeration/accepted (:ok report))))))))))))

(defn- budget-rejections
  [report]
  (filterv #(= :action-source/move-budget-exhausted (:rejection/error %))
           (:enumeration/rejected report)))

(def ^:private observed-world-hashes
  "Every world this fixture ever OBSERVES an edge into."
  (into #{(:world/hash world-b)}
        (map :world/hash)
        (vals world-for-qn)))

;;; ---------------------------------------------------------------------------
;;; The proof
;;; ---------------------------------------------------------------------------

(deftest a-second-edge-is-enumerated-under-a-prefix-without-a-seal-per-candidate
  (let [m (meter/atom-meter)
        reports (atom [])
        expander (chaining/path-expander (next-edge-source m reports))
        result (pareto/search-candidate-paths
                [parent] (:ok expander)
                {:objective-keys [:cut-edge-count :transitive-reach]
                 :max-path-length 2})
        paths (:path-search/results (:ok result))]
    (is (r/ok? expander) (pr-str expander))
    (is (r/ok? result) (pr-str result))
    (is (some #(= 2 (count (:path/edges %))) paths)
        "a genuine two-edge path came out of the prefix expansion")
    (testing "every prefix enumeration departed from the path's OBSERVED target"
      (is (seq @reports))
      (is (= (:world/hash world-b)
             (get-in (first @reports) [:report :enumeration/source-world
                                       :world/hash])))
      (is (every? #(contains? observed-world-hashes
                              (get-in % [:report :enumeration/source-world
                                         :world/hash]))
                  @reports)
          "no enumeration is ever rooted in a predicted world"))
    (testing "generating the candidate moves under the prefix cost nothing"
      (is (every? #(= {:meter/status :measured :meter/value 0}
                      (get-in % [:report :enumeration/moves-materializations]))
                  @reports)))
    (testing "six candidates, TWO seals — the branching factor is not paid"
      (is (= (set prefix-qns) (set (:offered (first @reports))))
          "under the one-edge prefix all six candidates are on offer")
      (is (= 6 (+ (count (get-in (first @reports)
                                 [:report :enumeration/moves]))
                  (count (budget-rejections (:report (first @reports))))))
          "all six were generated")
      (is (every? (fn [{:keys [offered report]}]
                    (= (count offered)
                       (+ (count (:enumeration/moves report))
                          (count (budget-rejections report)))))
                  @reports)
          "and at EVERY prefix depth every candidate offered is accounted for:
           it survived the budget, or it is a named budget rejection")
      (is (every? (fn [{:keys [report]}]
                    (every? #(= :action-source/move-budget-exhausted
                                (:rejection/error %))
                            (:enumeration/rejected report)))
                  @reports)
          "nothing was dropped for any other reason")
      (is (every? (fn [{:keys [offered report]}]
                    (every? (set offered)
                            (mapv #(get-in % [:move/action :qn])
                                  (:enumeration/moves report))))
                  @reports)
          "and every surviving move is one of the candidates offered")
      (is (every? #(= 2 (count (get-in % [:report :enumeration/moves])))
                  @reports))
      (is (every? #(= {:meter/status :measured :meter/value 2}
                      (get-in % [:report
                                 :enumeration/certified-materializations]))
                  @reports)
          "only the two the budget selected paid a seal")
      (is (= {:meter/status :measured :meter/value (* 2 (count @reports))}
             (meter/reading m))
          "the seal count follows the BUDGET — two per prefix — never the
           branching factor")
      (is (< (* 2 (count @reports))
             (reduce + (map #(count (:offered %)) @reports)))
          "and strictly fewer seals than candidates is the whole point")
      (is (every? #(true? (get-in % [:report :enumeration/truncated?]))
                  @reports)
          "the candidates that did not survive are REPORTED, never silently
           absent"))))

(deftest an-edge-may-not-be-reused-under-the-same-prefix
  (let [m (meter/atom-meter)
        reports (atom [])
        expander (:ok (chaining/path-expander (next-edge-source m reports)))
        batch (:ok (expander parent))
        children (:expansion/accepted batch)]
    (is (seq children))
    (is (every? #(= 2 (count (:path/edges %))) children))
    (is (every? #(= (:world/hash world-b)
                    (get-in % [:path/edges 1 :edge/source :world/hash]))
                children)
        "a second edge departs from the world the prefix already reached")
    (testing "a qn already acted on is filtered before it is ever generated"
      (is (not-any? #(= "demo/one" (get-in % [:move/action :qn]))
                    (mapcat #(get-in % [:report :enumeration/moves])
                            @reports)))
      (is (not-any? #(contains? (set (:offered %)) "demo/one") @reports)
          "it was never even offered as a candidate"))))
