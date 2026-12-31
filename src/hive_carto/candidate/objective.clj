;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.candidate.objective
  "Deterministic, WorldRef-bound architecture objective evaluator.

   The evaluator composes existing Carto partition/SCC calculations with
   injected historical evidence. Every metric is a minimization objective and
   carries the exact snapshot that produced it. Missing ownership, churn,
   recursive-impact or contract-density evidence abstains instead of inventing
   zero.

   Contract density enters as TWO components, never blended:
   `:contract-density/declared` counts only a contract a human declared, so an
   inferred one cannot move it; `:contract-density/inferable` counts what
   inference cannot reach even in principle. They are anti-correlated in
   practice, and one number hid that."
  (:require [hive-carto.artisan.carto.suggest.solver :as solver]
            [hive-carto.candidate.contract-density :as density]
            [hive-contracts.candidate.world :as world]
            [hive-dsl.result :as r]
            [malli.core :as m]))

(def Graph
  [:map {:closed true}
   [:nodes [:set [:string {:min 1}]]]
   [:edges [:set [:tuple [:string {:min 1}] [:string {:min 1}]]]]])

(def Assignment
  [:map-of [:string {:min 1}] :any])

(def ^:private graph-valid? (m/validator Graph))
(def ^:private assignment-valid? (m/validator Assignment))

(defn- measured
  [snapshot-ref value]
  {:metric/value value
   :metric/source snapshot-ref
   :metric/status :measured})

(defn- abstain
  [snapshot-ref reason]
  {:metric/source snapshot-ref
   :metric/status :abstain
   :metric/reason reason})

(defn- public-surface-count
  [edges assignment]
  (transduce (map (comp count val))
             +
             0
             (solver/cluster-public-surface edges assignment)))

(defn- ownership-violations
  [assignment owner-of owner-for-partition]
  (when (and (map? owner-of) (map? owner-for-partition))
    (reduce-kv
     (fn [n qn partition]
       (let [actual (get owner-of qn ::missing)
             allowed (get owner-for-partition partition ::missing)]
         (if (and (not= ::missing actual)
                  (not= ::missing allowed)
                  (not= actual allowed))
           (inc n)
           n)))
     0
     assignment)))

(defn- churn-cost
  [assignment baseline churn-of]
  (let [moved (->> assignment
                   (keep (fn [[qn partition]]
                           (when (not= partition (get baseline qn))
                             qn)))
                   set)]
    (when (and (map? churn-of)
               (every? #(contains? churn-of %) moved))
      (transduce (map #(double (get churn-of %))) + 0.0 moved))))

(def ^:private density-rows-valid?
  (m/validator [:sequential density/Row]))

(defn- contract-density-cost
  [rows]
  (when (and (sequential? rows)
             (seq rows)
             (density-rows-valid? rows))
    (density/blocking-weight rows density/declared?)))

(defn- inferable-density-cost
  [rows]
  (when (and (sequential? rows)
             (seq rows)
             (density-rows-valid? rows))
    (density/inferable-blocking-weight rows)))

(defn- raw-vector
  [world-ref graph assignment opts evidence baseline?]
  (let [edges          (:edges graph)
        breakdown      (solver/breakdown graph assignment opts)
        carto-source   (:world/carto world-ref)
        source-source  (:world/source world-ref)
        baseline       (:baseline-assignment opts)
        ownership      (ownership-violations
                        assignment
                        (:owner-of evidence)
                        (:owner-for-partition evidence))
        churn          (if baseline?
                         0.0
                         (churn-cost assignment baseline (:churn-of evidence)))
        transitive-key (if baseline?
                         :baseline-transitive-reach
                         :transitive-reach)
        transitive     (get evidence transitive-key)
        density-rows   (:contract-density-rows evidence)
        declared       (contract-density-cost density-rows)
        inferable      (inferable-density-cost density-rows)]
    {:scc-count
     (measured carto-source (:cycle breakdown))

     :cut-edge-count
     (measured carto-source (count (solver/cross-edges edges assignment)))

     :coupling
     (measured carto-source (:coupling breakdown))

     :architecture-direction
     (measured carto-source (:strata breakdown))

     :api-surface
     (measured carto-source (public-surface-count edges assignment))

     :size
     (measured carto-source (:size breakdown))

     :purity
     (measured carto-source (:purity breakdown))

     :keystone
     (measured carto-source (:keystone breakdown))

     :transitive-reach
     (if (number? transitive)
       (measured carto-source transitive)
       (abstain carto-source :missing-transitive-reach))

     :contract-density/declared
     (if (number? declared)
       (measured carto-source declared)
       (abstain carto-source :missing-contract-density-evidence))

     :contract-density/inferable
     (if (number? inferable)
       (measured carto-source inferable)
       (abstain carto-source :missing-inferable-density-evidence))

     :ownership
     (if (number? ownership)
       (measured source-source ownership)
       (abstain source-source :missing-ownership-evidence))

     :churn
     (if (number? churn)
       (measured source-source churn)
       (abstain source-source :missing-churn-evidence))}))

(defn- deltas
  [baseline candidate]
  (into (sorted-map)
        (keep (fn [[metric candidate-envelope]]
                (let [baseline-envelope (get baseline metric)]
                  (when (and (= :measured (:metric/status candidate-envelope))
                             (= :measured (:metric/status baseline-envelope)))
                    [metric (- (double (:metric/value candidate-envelope))
                               (double (:metric/value baseline-envelope)))]))))
        candidate))

(defn- evidence-error
  [world-ref config evidence]
  (let [binding-keys
        [:evidence/world-hash
         :evidence/carto-hash
         :evidence/source-hash]
        missing-bindings
        (when (map? evidence)
          (into [] (remove #(contains? evidence %)) binding-keys))
        evidence-hash (when (map? evidence) (world/sha256 evidence))
        claimed-hash
        (when (map? config)
          (or (:evidence-hash config)
              (:objective/evidence-hash config)))]
    (cond
      (not (map? evidence))
      (r/err :objective/invalid-evidence {:evidence evidence})

      (and (seq evidence) (seq missing-bindings))
      (r/err :objective/evidence-unbound
             {:objective/status :abstain
              :missing-bindings missing-bindings})

      (and (seq evidence)
           (not= (:world/hash world-ref)
                 (:evidence/world-hash evidence)))
      (r/err :objective/evidence-world-mismatch
             {:expected (:world/hash world-ref)
              :actual (:evidence/world-hash evidence)})

      (and (seq evidence)
           (not= (get-in world-ref [:world/carto :snapshot/hash])
                 (:evidence/carto-hash evidence)))
      (r/err :objective/evidence-carto-mismatch
             {:expected (get-in world-ref [:world/carto :snapshot/hash])
              :actual (:evidence/carto-hash evidence)})

      (and (seq evidence)
           (not= (get-in world-ref [:world/source :snapshot/hash])
                 (:evidence/source-hash evidence)))
      (r/err :objective/evidence-source-mismatch
             {:expected (get-in world-ref [:world/source :snapshot/hash])
              :actual (:evidence/source-hash evidence)})

      (and (seq evidence) (not= evidence-hash claimed-hash))
      (r/err :objective/evidence-config-mismatch
             {:objective/status :abstain
              :expected evidence-hash
              :actual claimed-hash})

      :else nil)))

(defn evaluate
  "Evaluate one assignment against explicit baseline.

   Non-empty evidence must carry immutable world/carto/source bindings and the
   caller config must carry :evidence-hash (or :objective/evidence-hash) equal
   to the canonical hash of the complete evidence envelope. Empty evidence is
   the explicit abstention path and may omit that config binding.

   Returns baseline, candidate vector and candidate-minus-baseline deltas. Same
   verified world+graph+assignment+caller config is bit-deterministic."
  [world-ref graph assignment config evidence]
  (let [world-check (world/verify-world world-ref)
        evidence-check (evidence-error world-ref config evidence)
        baseline (:baseline-assignment config)]
    (cond
      (r/err? world-check)
      (r/err :objective/invalid-world {:cause world-check})

      (some? evidence-check)
      evidence-check

      (not (graph-valid? graph))
      (r/err :objective/invalid-graph
             {:graph graph :explain (m/explain Graph graph)})

      (not (assignment-valid? assignment))
      (r/err :objective/invalid-assignment {:assignment assignment})

      (not (assignment-valid? baseline))
      (r/err :objective/missing-baseline {:baseline baseline})

      (not= (:nodes graph) (set (keys assignment)))
      (r/err :objective/incomplete-assignment
             {:expected (:nodes graph)
              :actual (set (keys assignment))})

      (not= (:nodes graph) (set (keys baseline)))
      (r/err :objective/incomplete-baseline
             {:expected (:nodes graph)
              :actual (set (keys baseline))})

      :else
      (let [opts (merge solver/default-opts config)
            evidence-hash (world/sha256 evidence)
            config-hash
            (world/sha256 {:objective/config config
                           :objective/evidence-hash evidence-hash})
            input-hash
            (world/sha256 {:objective/world-hash (:world/hash world-ref)
                           :objective/graph graph
                           :objective/assignment assignment
                           :objective/config-hash config-hash})
            baseline-vector
            (raw-vector world-ref graph baseline opts evidence true)
            candidate-vector
            (raw-vector world-ref graph assignment opts evidence false)
            result {:objective/world-hash (:world/hash world-ref)
                    :objective/evidence-hash evidence-hash
                    :objective/config-hash config-hash
                    :objective/input-hash input-hash
                    :objective/baseline baseline-vector
                    :objective/vector candidate-vector
                    :objective/delta
                    (deltas baseline-vector candidate-vector)}]
        (if (m/validate world/ObjectiveVector candidate-vector)
          (r/ok result)
          (r/err :objective/invalid-vector
                 {:vector candidate-vector
                  :explain
                  (m/explain world/ObjectiveVector candidate-vector)}))))))

