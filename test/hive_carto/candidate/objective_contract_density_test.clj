;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.candidate.objective-contract-density-test
  "Contract density as a search objective: the abstention work queue, summed."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.candidate.contract-density :as density]
            [hive-carto.candidate.fixtures :as fixtures]
            [hive-carto.candidate.objective :as objective]
            [hive-carto.candidate.pareto :as pareto]
            [hive-contracts.candidate.world :as world]
            [hive-dsl.result :as r]
            [malli.core :as m]))

(def world-ref (fixtures/sealed-world "a"))

(def graph
  {:nodes #{"demo.subject/hub" "demo.subject/leaf" "demo.subject/anchored"}
   :edges #{["demo.subject/hub" "demo.subject/leaf"]
            ["demo.subject/anchored" "demo.subject/hub"]}})

(def assignment
  {"demo.subject/hub" :one
   "demo.subject/leaf" :one
   "demo.subject/anchored" :one})

(def caller-counts
  {"demo.subject/hub" 5
   "demo.subject/leaf" 0
   "demo.subject/anchored" 7})

(def subject-uncontracted
  (str "(ns demo.subject\n"
       "  (:require [malli.core :as m]))\n\n"
       "(defn hub [x] x)\n\n"
       "(defn leaf [x] x)\n\n"
       "(defn anchored [x] x)\n\n"
       "(m/=> anchored [:=> [:cat :int] :int])\n"))

(def subject-with-hub-contract
  (str subject-uncontracted
       "(m/=> hub [:=> [:cat :int] :int])\n"))

(def subject-with-inferred-hub-contract
  "The same hub, contracted from OBSERVED SAMPLES rather than a human's word."
  (str subject-uncontracted
       "(m/=> hub [:=> {:provenance/kind :inferred-runtime\n"
       "                :provenance/samples 5}\n"
       "           [:cat :int] :int])\n"))

(defn- rows
  ([source] (rows source (constantly nil)))
  ([source inferable-fn]
   (density/source-rows "demo/subject.clj" source caller-counts inferable-fn)))

(defn- evidence
  ([source] (evidence source (constantly nil)))
  ([source inferable-fn]
   (cond-> {:evidence/world-hash (:world/hash world-ref)
            :evidence/carto-hash
            (get-in world-ref [:world/carto :snapshot/hash])
            :evidence/source-hash
            (get-in world-ref [:world/source :snapshot/hash])}
     source (assoc :contract-density-rows (rows source inferable-fn)))))

(defn- config
  [ev]
  {:baseline-assignment assignment
   :max-coupling 0
   :max-public 0
   :size-lo 1
   :size-hi 3
   :strata {"demo.subject/hub" 1
            "demo.subject/leaf" 0
            "demo.subject/anchored" 2}
   :evidence-hash (world/sha256 ev)})

(defn- evaluate-with
  [ev]
  (objective/evaluate world-ref graph assignment (config ev) ev))

(defn- density-metric
  "The DECLARED contract-density component — the one the card says only a
   human's word may move."
  [ev]
  (get-in (evaluate-with ev) [:ok :objective/vector :contract-density/declared]))

(defn- inferable-metric
  [ev]
  (get-in (evaluate-with ev) [:ok :objective/vector :contract-density/inferable]))

(deftest contract-density-enters-the-vector-as-two-separate-components
  (let [result (:ok (evaluate-with
                     (evidence subject-uncontracted
                               {"demo.subject/hub" true
                                "demo.subject/leaf" false})))
        v (:objective/vector result)]
    (is (contains? v :contract-density/declared))
    (is (contains? v :contract-density/inferable))
    (is (not (contains? v :contract-density))
        "the blended number is gone: declared and inferable density are
         anti-correlated, so one figure could only hide that")
    (is (m/validate world/ObjectiveVector v)
        (pr-str (m/explain world/ObjectiveVector v)))
    (doseq [k [:contract-density/declared :contract-density/inferable]]
      (is (= :measured (get-in v [k :metric/status])) (str k))
      (is (= (:world/carto world-ref) (get-in v [k :metric/source]))
          "the metric carries the exact snapshot that produced it"))
    (testing "they answer different questions about the same world"
      (is (= 7 (get-in v [:contract-density/declared :metric/value])))
      (is (= 1 (get-in v [:contract-density/inferable :metric/value]))
          "only the leaf is beyond inference; the hub a dry-run can reach"))))

(deftest installing-a-contract-on-the-top-blocker-lowers-the-objective
  (let [before (rows subject-uncontracted)
        after  (rows subject-with-hub-contract)
        head   (first (density/rank before))]
    (is (= "demo.subject/hub" (:density/qn head)))
    (is (= 6 (:density/blocking-score head)))
    (testing "the quantity is the summed work queue, counting declared only"
      (is (= 7 (density/blocking-weight before density/declared?)))
      (is (= 1 (density/blocking-weight after density/declared?))))
    (testing "no form was deleted to earn the improvement"
      (is (= (:density/forms (density/summarize before))
             (:density/forms (density/summarize after)))))
    (let [b (density-metric (evidence subject-uncontracted))
          a (density-metric (evidence subject-with-hub-contract))]
      (is (= :measured (:metric/status b)))
      (is (= :measured (:metric/status a)))
      (is (< (:metric/value a) (:metric/value b)))
      (is (= 6 (- (:metric/value b) (:metric/value a)))
          "exactly the anchor positions the installed contract was blocking"))))

(deftest an-inferred-contract-does-not-move-the-declared-objective
  (testing "the guessed contract IS a contract — the scan sees it"
    (is (= :inferred
           (:density/provenance
            (first (filter #(= "demo.subject/hub" (:density/qn %))
                           (rows subject-with-inferred-hub-contract)))))))
  (let [uncontracted (density-metric (evidence subject-uncontracted))
        guessed      (density-metric (evidence subject-with-inferred-hub-contract))
        declared     (density-metric (evidence subject-with-hub-contract))]
    (is (= :measured (:metric/status guessed)))
    (is (= (:metric/value uncontracted) (:metric/value guessed))
        "an objective that counted inferred contracts could inflate its own
         score by guessing; this one cannot")
    (is (< (:metric/value declared) (:metric/value guessed))
        "and a HUMAN's contract on the same form still pays")))

(deftest an-absent-row-layer-abstains-with-a-typed-reason
  (doseq [[label ev]
          [["no evidence at all" {}]
           ["bound evidence carrying no row layer" (evidence nil)]
           ["a row layer that observed nothing"
            (assoc (evidence nil) :contract-density-rows [])]
           ["rows that are not rows"
            (assoc (evidence nil) :contract-density-rows [{:nope 1}])]
           ["a row layer that is not a collection"
            (assoc (evidence nil) :contract-density-rows :carto-was-empty)]]]
    (testing label
      (let [d (density-metric ev)
            i (inferable-metric ev)]
        (is (= :abstain (:metric/status d)))
        (is (= :missing-contract-density-evidence (:metric/reason d)))
        (is (= :abstain (:metric/status i)))
        (is (= :missing-inferable-density-evidence (:metric/reason i))
            "each component names the layer IT was missing")
        (doseq [v [d i]]
          (is (not (contains? v :metric/value))
              "a missing edge layer never reads as perfectly contracted"))))))

(deftest an-unobserved-caller-layer-abstains-a-genuine-zero-does-not
  (let [row (fn [caller-count]
              [{:density/qn (first (keys assignment))
                :density/file "x.clj"
                :density/provenance :none
                :density/caller-count caller-count
                :density/inferable? false}])
        metric (fn [caller-count]
                 (density-metric
                  (assoc (evidence nil) :contract-density-rows (row caller-count))))]
    (testing "rows present, caller layer never observed"
      (let [v (metric nil)]
        (is (= :abstain (:metric/status v)))
        (is (= :missing-contract-density-evidence (:metric/reason v)))
        (is (not (contains? v :metric/value))
            "an empty carto must never let a world score better than a measured one")))
    (testing "caller layer observed, and the count really is zero"
      (let [v (metric 0)]
        (is (= :measured (:metric/status v)))
        (is (= 1 (:metric/value v))
            "one anchor: the form itself")))
    (testing "an unobserved count and a genuine zero are different answers"
      (is (not= (:metric/status (metric nil))
                (:metric/status (metric 0)))))))

(deftest an-unobserved-dry-run-abstains-only-the-inferable-component
  (let [ev (evidence subject-uncontracted)]
    (testing "the declared component needs no dry-run and still measures"
      (is (= :measured (:metric/status (density-metric ev))))
      (is (= 7 (:metric/value (density-metric ev)))))
    (testing "the inferable component abstains rather than reading nil as false"
      (let [v (inferable-metric ev)]
        (is (= :abstain (:metric/status v)))
        (is (= :missing-inferable-density-evidence (:metric/reason v)))
        (is (not (contains? v :metric/value))
            "an unobserved cell is not a negative observation, and a world that
             was never dry-run must not score as though nothing is inferable"))))
  (testing "an observed dry-run measures, and observing MORE raises the cost"
    (let [reachable (inferable-metric
                     (evidence subject-uncontracted
                               {"demo.subject/hub" true "demo.subject/leaf" true}))
          hopeless  (inferable-metric
                     (evidence subject-uncontracted
                               {"demo.subject/hub" false "demo.subject/leaf" false}))]
      (is (= :measured (:metric/status reachable)))
      (is (= 0 (:metric/value reachable)))
      (is (= 7 (:metric/value hopeless)))
      (is (< (:metric/value reachable) (:metric/value hopeless))))))

(deftest evaluation-stays-bit-deterministic-with-the-new-metric
  (let [ev  (evidence subject-uncontracted)
        cfg (config ev)
        a   (objective/evaluate world-ref graph assignment cfg ev)
        b   (objective/evaluate world-ref graph assignment cfg ev)]
    (is (r/ok? a) (pr-str a))
    (is (= a b))
    (is (= (get-in a [:ok :objective/input-hash])
           (get-in b [:ok :objective/input-hash])))
    (is (= (get-in a [:ok :objective/vector])
           (get-in b [:ok :objective/vector])))
    (testing "a different row layer is a different input"
      (let [other (evidence subject-with-hub-contract)]
        (is (not= (get-in a [:ok :objective/input-hash])
                  (get-in (evaluate-with other)
                          [:ok :objective/input-hash])))))))

(defn- envelope
  ([] {:metric/source (:world/carto world-ref)
       :metric/status :abstain
       :metric/reason :missing-contract-density-evidence})
  ([value] {:metric/value value
            :metric/source (:world/carto world-ref)
            :metric/status :measured}))

(defn- point
  [id cut density]
  {:pareto/id id
   :pareto/objectives {:cut-edge-count (envelope cut)
                       :contract-density/declared density}
   :pareto/value {:layout id}})

(deftest dominance-refuses-to-compare-across-a-contract-density-abstention
  (let [ks     [:cut-edge-count :contract-density/declared]
        blind  (point "blind" 0 (envelope))
        known  (point "known" 1 (envelope 7))
        better (point "better" 0 (envelope 3))]
    (testing "an abstention is not a zero that wins"
      (is (not (pareto/dominates? ks blind known)))
      (is (not (pareto/dominates? ks known blind))))
    (testing "the same shape decides once the metric is measured"
      (is (pareto/dominates? ks better known)))
    (testing "the abstaining point survives the front instead of being culled"
      (is (= #{"better" "blind"}
             (set (map :pareto/id
                       (pareto/pareto-front [known better blind] ks))))))))
