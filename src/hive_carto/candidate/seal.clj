;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.candidate.seal
  "Bind reprojection, verification, objective comparison, and path evidence to
   one already sealed WorldRef.

   This is the pure sealing gate. Effectful reprojection/build/test runners stay
   behind their existing ports and submit receipts here. An abstention is
   preserved as unknown assurance; it is never promoted to verification."
  (:require [hive-contracts.candidate.world :as world]
            [hive-dsl.result :as r]
            [malli.core :as m]))

(def ReprojectionReceipt
  [:map {:closed true}
   [:reprojection/world-basis-hash world/Sha256]
   [:reprojection/source-hash world/Sha256]
   [:reprojection/carto-hash world/Sha256]
   [:reprojection/status [:enum :complete :owed]]
   [:reprojection/owed {:optional true} [:vector :keyword]]])

(def VerificationEvidence
  [:map {:closed true}
   [:evidence/rung :keyword]
   [:evidence/status [:enum :verified :refuted :abstain]]
   [:evidence/world-basis-hash world/Sha256]
   [:evidence/source world/SnapshotRef]
   [:evidence/detail {:optional true} :string]])

(def PathWitness
  [:map {:closed true}
   [:path/source-world-hash world/Sha256]
   [:path/target-world-hash world/Sha256]
   [:path/edge-ids [:vector world/Sha256]]
   [:path/status [:enum :verified :refuted :abstain]]])

(def CandidateSeal
  [:map {:closed true}
   [:seal/version [:= 1]]
   [:seal/world world/WorldRef]
   [:seal/reprojection ReprojectionReceipt]
   [:seal/evidence [:vector {:min 1} VerificationEvidence]]
   [:seal/path PathWitness]
   [:seal/predicted world/ObjectiveVector]
   [:seal/actual world/ObjectiveVector]
   [:seal/delta [:map-of :keyword number?]]
   [:seal/status [:enum :verified :refuted :abstain]]
   [:seal/assurance world/Assurance]
   [:seal/hash world/Sha256]])

(def Reconciliation
  [:map {:closed true}
   [:reconciliation/status [:enum :same :owed]]
   [:reconciliation/expected-hash world/Sha256]
   [:reconciliation/observed-hash world/Sha256]
   [:reconciliation/owed [:vector :keyword]]])

(def ^:private reprojection-valid? (m/validator ReprojectionReceipt))
(def ^:private evidence-valid? (m/validator [:vector {:min 1}
                                             VerificationEvidence]))
(def ^:private path-valid? (m/validator PathWitness))
(def ^:private objectives-valid? (m/validator world/ObjectiveVector))
(def ^:private candidate-seal-schema-valid? (m/validator CandidateSeal))

(defn verification-status
  "Conservative aggregation: refutation dominates abstention, and an empty or
   unknown status set abstains."
  [statuses]
  (let [statuses (set statuses)]
    (cond
      (contains? statuses :refuted) :refuted
      (or (empty? statuses)
          (contains? statuses :abstain)
          (not (every? #{:verified :refuted :abstain} statuses)))
      :abstain
      :else :verified)))

(defn compare-objectives
  "Return actual-minus-predicted deltas for metrics measured on both sides."
  [predicted actual]
  (into (sorted-map)
        (keep (fn [[metric actual-envelope]]
                (let [predicted-envelope (get predicted metric)]
                  (when (and (= :measured (:metric/status predicted-envelope))
                             (= :measured (:metric/status actual-envelope)))
                    [metric
                     (- (double (:metric/value actual-envelope))
                        (double (:metric/value predicted-envelope)))]))))
        actual))

(defn- snapshots
  [world-ref]
  (into #{(:world/source world-ref)
          (:world/carto world-ref)
          (:world/action-algebra world-ref)}
        (map (comp :projection/snapshot val))
        (:world/projections world-ref)))

(defn- current-objective-sources?
  [world-ref objectives]
  (let [allowed (snapshots world-ref)]
    (every? #(contains? allowed (:metric/source %))
            (vals objectives))))

(defn- current-evidence-sources?
  [world-ref evidence]
  (let [allowed (snapshots world-ref)]
    (every? #(contains? allowed (:evidence/source %)) evidence)))

(defn- assurance-for
  [status]
  (case status
    :verified (assoc world/default-assurance
                     :transition :verified
                     :path :verified)
    :refuted (assoc world/default-assurance
                    :transition :refuted
                    :path :refuted)
    world/default-assurance))

(defn- aggregate-status
  [evidence predicted actual path]
  (verification-status
   (concat
    (map :evidence/status evidence)
    [(:path/status path)]
    (map #(case (:metric/status %)
            :measured :verified
            :abstain :abstain)
         (vals predicted))
    (map #(case (:metric/status %)
            :measured :verified
            :abstain :abstain)
         (vals actual)))))

(defn candidate-seal?
  "Total predicate including source bindings, conservative assurance, and hash."
  [x]
  (let [world-ref    (:seal/world x)
        reprojection (:seal/reprojection x)
        evidence     (:seal/evidence x)
        predicted    (:seal/predicted x)
        actual       (:seal/actual x)
        path         (:seal/path x)
        status       (aggregate-status evidence predicted actual path)]
    (and (candidate-seal-schema-valid? x)
         (world/world-ref? world-ref)
         (= :complete (:reprojection/status reprojection))
         (empty? (:reprojection/owed reprojection))
         (= (:world/basis-hash world-ref)
            (:reprojection/world-basis-hash reprojection))
         (= (get-in world-ref [:world/source :snapshot/hash])
            (:reprojection/source-hash reprojection))
         (= (get-in world-ref [:world/carto :snapshot/hash])
            (:reprojection/carto-hash reprojection))
         (every? #(= (:world/basis-hash world-ref)
                     (:evidence/world-basis-hash %))
                 evidence)
         (current-evidence-sources? world-ref evidence)
         (= (:world/hash world-ref) (:path/target-world-hash path))
         (= (set (keys predicted)) (set (keys actual)))
         (current-objective-sources? world-ref predicted)
         (current-objective-sources? world-ref actual)
         (= (:seal/delta x) (compare-objectives predicted actual))
         (= (:seal/status x) status)
         (= (:seal/assurance x) (assurance-for status))
         (= (:seal/hash x)
            (world/sha256 (dissoc x :seal/hash))))))

(defn bind-verification
  "Bind current receipts and evidence to an already sealed WorldRef.

   predicted and actual are ObjectiveVectors. Every metric source must be a
   snapshot contained by the WorldRef. Reprojection debt and all mismatched
   bindings are refused before a CandidateSeal can be constructed."
  [world-ref reprojection evidence predicted actual path]
  (let [world-result (world/verify-world world-ref)]
    (cond
      (r/err? world-result)
      (r/err :candidate-seal/invalid-world {:cause world-result})

      (not (reprojection-valid? reprojection))
      (r/err :candidate-seal/invalid-reprojection
             {:reprojection reprojection
              :explain (m/explain ReprojectionReceipt reprojection)})

      (= :owed (:reprojection/status reprojection))
      (r/err :candidate-seal/reprojection-owed
             {:owed (or (:reprojection/owed reprojection)
                        [:carto-reprojection])})

      (seq (:reprojection/owed reprojection))
      (r/err :candidate-seal/incoherent-reprojection
             {:owed (:reprojection/owed reprojection)})

      (not= (:world/basis-hash world-ref)
            (:reprojection/world-basis-hash reprojection))
      (r/err :candidate-seal/stale-reprojection
             {:expected (:world/basis-hash world-ref)
              :actual (:reprojection/world-basis-hash reprojection)})

      (not= (get-in world-ref [:world/source :snapshot/hash])
            (:reprojection/source-hash reprojection))
      (r/err :candidate-seal/source-mismatch)

      (not= (get-in world-ref [:world/carto :snapshot/hash])
            (:reprojection/carto-hash reprojection))
      (r/err :candidate-seal/carto-mismatch)

      (not (evidence-valid? evidence))
      (r/err :candidate-seal/invalid-evidence
             {:evidence evidence})

      (not-every? #(= (:world/basis-hash world-ref)
                      (:evidence/world-basis-hash %))
                  evidence)
      (r/err :candidate-seal/stale-evidence)

      (not (current-evidence-sources? world-ref evidence))
      (r/err :candidate-seal/evidence-source-mismatch)

      (not (path-valid? path))
      (r/err :candidate-seal/invalid-path {:path path})

      (not= (:world/hash world-ref)
            (:path/target-world-hash path))
      (r/err :candidate-seal/path-target-mismatch
             {:expected (:world/hash world-ref)
              :actual (:path/target-world-hash path)})

      (not (and (objectives-valid? predicted)
                (objectives-valid? actual)))
      (r/err :candidate-seal/invalid-objectives)

      (not= (set (keys predicted)) (set (keys actual)))
      (r/err :candidate-seal/objective-key-mismatch
             {:predicted (set (keys predicted))
              :actual (set (keys actual))})

      (not (and (current-objective-sources? world-ref predicted)
                (current-objective-sources? world-ref actual)))
      (r/err :candidate-seal/objective-source-mismatch)

      :else
      (let [status    (aggregate-status evidence predicted actual path)
            unsigned  {:seal/version 1
                       :seal/world world-ref
                       :seal/reprojection reprojection
                       :seal/evidence (vec evidence)
                       :seal/path path
                       :seal/predicted predicted
                       :seal/actual actual
                       :seal/delta (compare-objectives predicted actual)
                       :seal/status status
                       :seal/assurance (assurance-for status)}
            sealed    (assoc unsigned :seal/hash (world/sha256 unsigned))]
        (if (candidate-seal? sealed)
          (r/ok sealed)
          (r/err :candidate-seal/invalid-seal
                 {:seal sealed
                  :explain (m/explain CandidateSeal sealed)}))))))

(defn reconciliation-state
  "Compare expected and observed sealed worlds after a crash.

   Equality returns :same. Any divergence returns explicit owed component
   markers; this function does not claim to have repaired external systems."
  [expected observed]
  (let [expected-result (world/verify-world expected)
        observed-result (world/verify-world observed)]
    (cond
      (r/err? expected-result)
      (r/err :candidate-seal/invalid-expected-world
             {:cause expected-result})

      (r/err? observed-result)
      (r/err :candidate-seal/invalid-observed-world
             {:cause observed-result})

      :else
      (let [component-keys [[:world/source :source]
                            [:world/carto :carto]
                            [:world/action-algebra :action-algebra]
                            [:world/projections :projections]]
            owed (cond-> (->> component-keys
                              (keep (fn [[k marker]]
                                      (when (not= (get expected k)
                                                  (get observed k))
                                        marker)))
                              vec)
                   (not= (:world/hash expected) (:world/hash observed))
                   (conj :world-seal))]
        (r/ok
         {:reconciliation/status (if (seq owed) :owed :same)
          :reconciliation/expected-hash (:world/hash expected)
          :reconciliation/observed-hash (:world/hash observed)
          :reconciliation/owed owed})))))
