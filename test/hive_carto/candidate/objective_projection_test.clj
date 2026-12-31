;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.candidate.objective-projection-test
  (:require [clojure.test :refer [deftest is]]
            [clojure.test.check.generators :as gen]
            [hive-carto.candidate.objective-projection :as projection]
            [hive-contracts.candidate.world :as world]
            [hive-dsl.result :as r]
            [hive-schemas.test :as schemas-test]
            [hive-test.trifecta :as trifecta]))

(schemas-test/deftrifecta-from-schema objective-row-value
  clojure.core/identity
  {:in projection/ObjectiveRow
   :out projection/ObjectiveRow
   :rel =
   :mutation true
   :num-tests 40})

(def measured-row
  {:objective/world-hash (apply str (repeat 64 "a"))
   :objective/basis-hash (apply str (repeat 64 "b"))
   :objective/lineage "branch-a"
   :objective/metric :coupling
   :objective/source-hash (apply str (repeat 64 "c"))
   :objective/status :measured
   :objective/value 4
   :objective/authority :cache-only
   :objective/proof? false})

(def abstaining-row
  (-> measured-row
      (assoc :objective/status :abstain
             :objective/reason :missing)
      (dissoc :objective/value)))

(trifecta/deftrifecta objective-row-coherence
  projection/objective-row?
  {:gen (gen/elements [measured-row
                       abstaining-row
                       (dissoc measured-row :objective/value)])
   :pred boolean?
   :num-tests 40
   :mutations [["accept-all" (constantly true)]
               ["reject-all" (constantly false)]]
   :assert (fn []
             (is (projection/objective-row? measured-row))
             (is (projection/objective-row? abstaining-row))
             (is (not
                  (projection/objective-row?
                   (dissoc measured-row :objective/value)))))})

(defn- snapshot-ref
  [system ch]
  {:snapshot/system system
   :snapshot/id (str (name system) "-" ch)
   :snapshot/hash (apply str (repeat 64 ch))
   :snapshot/lineage (str "lineage-" ch)
   :snapshot/as-of (str (name system) "-as-of-" ch)})

(defn- sealed-world
  [ch]
  (:ok
   (world/seal-world
    {:world/version 1
     :world/source (snapshot-ref :git ch)
     :world/carto (snapshot-ref :carto ch)
     :world/action-algebra (snapshot-ref :action-algebra ch)})))

(defn- objectives
  [world-ref]
  {:coupling
   {:metric/value 4
    :metric/source (:world/carto world-ref)
    :metric/status :measured}
   :churn
   {:metric/source (:world/source world-ref)
    :metric/status :abstain
    :metric/reason :missing-churn}})

(defrecord AtomSink [state]
  projection/IObjectiveProjectionSink
  (replace-world-objectives! [_ key rows]
    (swap! state assoc key rows)
    (r/ok :replaced))
  (read-world-objectives [_ key]
    (r/ok (get @state key))))

(deftest materialization-is-deterministic-source-bound-and-cache-only
  (let [world-ref (sealed-world "a")
        a (projection/materialize world-ref (objectives world-ref))
        b (projection/materialize world-ref (objectives world-ref))
        value (:ok a)]
    (is (r/ok? a) (pr-str a))
    (is (= a b))
    (is (projection/objective-projection? value))
    (is (= [:churn :coupling]
           (mapv :objective/metric
                 (:objective-projection/rows value))))
    (is (every? #(contains? % :objective/source-hash)
                (:objective-projection/rows value)))
    (is (every? #(= :cache-only (:objective/authority %))
                (:objective-projection/rows value)))
    (is (every? #(false? (:objective/proof? %))
                (:objective-projection/rows value)))))

(deftest stale-metric-source-is-refused
  (let [world-ref (sealed-world "a")
        stale (assoc-in (objectives world-ref)
                        [:coupling :metric/source]
                        (snapshot-ref :carto "b"))]
    (is (= :objective-projection/stale-source
           (:error (projection/materialize world-ref stale))))))

(deftest rebuild-is-idempotent-and-branch-isolated
  (let [state (atom {})
        sink (->AtomSink state)
        world-a (sealed-world "a")
        world-b (sealed-world "b")
        result-a (projection/rebuild! sink world-a (objectives world-a))
        first-state @state
        repeated (projection/rebuild! sink world-a (objectives world-a))
        result-b (projection/rebuild! sink world-b (objectives world-b))]
    (is (r/ok? result-a) (pr-str result-a))
    (is (= result-a repeated))
    (is (= first-state (dissoc @state
                               (projection/projection-key world-b))))
    (is (r/ok? result-b) (pr-str result-b))
    (is (= 2 (count @state)))
    (is (not= (projection/projection-key world-a)
              (projection/projection-key world-b)))))

(deftest reconciliation-is-idempotent-read-back-verified-and-cache-only
  (let [world (sealed-world "a")
        state (atom {})
        writes (atom 0)
        reads (atom 0)
        sink
        (:ok
         (projection/fn-objective-projection-sink
          {:replace-fn
           (fn [key rows]
             (swap! writes inc)
             (swap! state assoc key rows)
             (r/ok :replaced))
           :read-fn
           (fn [key]
             (swap! reads inc)
             (r/ok (get @state key)))}))
        first-result (projection/reconcile! sink world (objectives world))
        second-result (projection/reconcile! sink world (objectives world))
        first-receipt (:ok first-result)
        second-receipt (:ok second-result)]
    (is (r/ok? first-result) (pr-str first-result))
    (is (r/ok? second-result) (pr-str second-result))
    (is (= :replaced (:projection-receipt/status first-receipt)))
    (is (= :unchanged (:projection-receipt/status second-receipt)))
    (is (= 1 @writes))
    (is (= 3 @reads))
    (is (= :cache-only
           (:projection-receipt/authority first-receipt)))
    (is (false? (:projection-receipt/proof? first-receipt)))
    (is (true? (:projection-receipt/readback? first-receipt)))
    (is (= (get @state (projection/projection-key world))
           (:projection-receipt/rows first-receipt)))))

(deftest reconciliation-refuses-adapter-and-readback-failures
  (let [world (sealed-world "a")
        values (objectives world)
        mismatch-sink
        (:ok
         (projection/fn-objective-projection-sink
          {:replace-fn (fn [_ _] (r/ok :ignored))
           :read-fn (fn [_] (r/ok []))}))
        non-result-read
        (:ok
         (projection/fn-objective-projection-sink
          {:replace-fn (fn [_ _] (r/ok :unused))
           :read-fn (fn [_] :not-a-result)}))
        non-result-write
        (:ok
         (projection/fn-objective-projection-sink
          {:replace-fn (fn [_ _] :not-a-result)
           :read-fn (fn [_] (r/ok []))}))]
    (is (= :objective-projection/invalid-sink-adapter
           (:error
            (projection/fn-objective-projection-sink
             {:replace-fn identity}))))
    (is (= :objective-projection/readback-mismatch
           (:error
            (projection/reconcile! mismatch-sink world values))))
    (is (= :objective-projection/non-result-read
           (:error
            (projection/reconcile! non-result-read world values))))
    (is (= :objective-projection/non-result-write
           (:error
            (projection/reconcile! non-result-write world values))))))
