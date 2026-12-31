;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.candidate.objective-projection
  "Stratum-compatible row projection for sealed-world objective analytics.

   This namespace defines only a value contract and a replace-by-world port;
   hive-carto has no live Stratum dependency. Datahike/WorldRef remains
   authority. Projected rows are cache-only and can be rebuilt deterministically
   from the authoritative objective vector."
  (:require [hive-contracts.candidate.world :as world]
            [hive-dsl.result :as r]
            [malli.core :as m]))

(def ObjectiveRow
  [:map {:closed true}
   [:objective/world-hash world/Sha256]
   [:objective/basis-hash world/Sha256]
   [:objective/lineage world/NonBlankString]
   [:objective/metric :keyword]
   [:objective/source-hash world/Sha256]
   [:objective/status [:enum :measured :abstain]]
   [:objective/value {:optional true} number?]
   [:objective/reason {:optional true} :keyword]
   [:objective/authority [:= :cache-only]]
   [:objective/proof? [:= false]]])

(def ObjectiveProjection
  [:map {:closed true}
   [:objective-projection/version [:= 1]]
   [:objective-projection/key world/Sha256]
   [:objective-projection/world world/WorldRef]
   [:objective-projection/rows [:vector ObjectiveRow]]
   [:objective-projection/authority [:= :cache-only]]
   [:objective-projection/proof? [:= false]]
   [:objective-projection/hash world/Sha256]])

(def ^:private row-schema-valid? (m/validator ObjectiveRow))
(def ^:private projection-schema-valid? (m/validator ObjectiveProjection))
(def ^:private objectives-valid? (m/validator world/ObjectiveVector))

(defprotocol IObjectiveProjectionSink
  "Replace-by-world analytics port suitable for a Stratum adapter.

   replace-world-objectives! must atomically replace the rows for projection-key
   within the sink and return a Result. Replaying identical rows is idempotent.
   read-world-objectives returns a Result and is intended for reconciliation,
   not as proof authority."
  (replace-world-objectives! [sink projection-key rows])
  (read-world-objectives [sink projection-key]))

(defn projection-key
  "Branch-isolated deterministic key for a sealed world."
  [world-ref]
  (world/sha256
   [:stratum-objectives/v1
    (:world/hash world-ref)
    (get-in world-ref [:world/source :snapshot/lineage])]))

(defn objective-row?
  "Total row predicate including measured/abstain value coherence."
  [row]
  (and (row-schema-valid? row)
       (case (:objective/status row)
         :measured (and (contains? row :objective/value)
                        (not (contains? row :objective/reason)))
         :abstain (not (contains? row :objective/value))
         false)))

(defn- row-bound-to-world?
  [world-ref row]
  (let [refs (into [(:world/source world-ref)
                    (:world/carto world-ref)
                    (:world/action-algebra world-ref)]
                   (map (comp :projection/snapshot val))
                   (:world/projections world-ref))]
    (and (= (:world/hash world-ref)
            (:objective/world-hash row))
         (= (:world/basis-hash world-ref)
            (:objective/basis-hash row))
         (= (get-in world-ref [:world/source :snapshot/lineage])
            (:objective/lineage row))
         (contains? (into #{} (map :snapshot/hash) refs)
                    (:objective/source-hash row)))))

(defn objective-projection?
  "Total projection predicate including nested WorldRef and content hash."
  [x]
  (let [world-ref (:objective-projection/world x)
        rows      (:objective-projection/rows x)]
    (and (projection-schema-valid? x)
         (world/world-ref? world-ref)
         (every? objective-row? rows)
         (every? #(row-bound-to-world? world-ref %) rows)
         (= (count rows)
            (count (into #{} (map :objective/metric) rows)))
         (= rows (->> rows
                      (sort-by (comp pr-str :objective/metric))
                      vec))
         (= (:objective-projection/key x)
            (projection-key world-ref))
         (= (:objective-projection/hash x)
            (world/sha256
             (dissoc x :objective-projection/hash))))))

(defn- snapshots
  [world-ref]
  (into #{(:world/source world-ref)
          (:world/carto world-ref)
          (:world/action-algebra world-ref)}
        (map (comp :projection/snapshot val))
        (:world/projections world-ref)))

(defn- envelope->row
  [world-ref metric envelope]
  (cond-> {:objective/world-hash (:world/hash world-ref)
           :objective/basis-hash (:world/basis-hash world-ref)
           :objective/lineage
           (get-in world-ref [:world/source :snapshot/lineage])
           :objective/metric metric
           :objective/source-hash
           (get-in envelope [:metric/source :snapshot/hash])
           :objective/status (:metric/status envelope)
           :objective/authority :cache-only
           :objective/proof? false}
    (= :measured (:metric/status envelope))
    (assoc :objective/value (:metric/value envelope))

    (:metric/reason envelope)
    (assoc :objective/reason (:metric/reason envelope))))

(defn materialize
  "Deterministically materialize Stratum-compatible rows from authority."
  [world-ref objectives]
  (let [world-result (world/verify-world world-ref)]
    (cond
      (r/err? world-result)
      (r/err :objective-projection/invalid-world
             {:cause world-result})

      (not (objectives-valid? objectives))
      (r/err :objective-projection/invalid-objectives
             {:objectives objectives
              :explain (m/explain world/ObjectiveVector objectives)})

      (not-every? #(contains? (snapshots world-ref) (:metric/source %))
                  (vals objectives))
      (r/err :objective-projection/stale-source)

      :else
      (let [rows
            (->> objectives
                 (sort-by (comp pr-str key))
                 (mapv (fn [[metric envelope]]
                         (envelope->row world-ref metric envelope))))
            unsigned
            {:objective-projection/version 1
             :objective-projection/key (projection-key world-ref)
             :objective-projection/world world-ref
             :objective-projection/rows rows
             :objective-projection/authority :cache-only
             :objective-projection/proof? false}
            projection
            (assoc unsigned
                   :objective-projection/hash (world/sha256 unsigned))]
        (if (objective-projection? projection)
          (r/ok projection)
          (r/err :objective-projection/invalid-projection
                 {:projection projection
                  :explain
                  (m/explain ObjectiveProjection projection)}))))))

(defn rebuild!
  "Replace one world's analytic rows from a deterministic materialization."
  [sink world-ref objectives]
  (let [projection-result (materialize world-ref objectives)]
    (if (r/err? projection-result)
      projection-result
      (let [projection (:ok projection-result)
            result
            (try
              (replace-world-objectives!
               sink
               (:objective-projection/key projection)
               (:objective-projection/rows projection))
              (catch Throwable t
                (r/err :objective-projection/sink-exception
                       {:message (.getMessage t)})))]
        (cond
          (r/ok? result)
          (r/ok projection)

          (r/err? result)
          (r/err :objective-projection/write-failed {:cause result})

          :else
          (r/err :objective-projection/non-result-sink
                 {:returned result}))))))

(defrecord FnObjectiveProjectionSink [replace-fn read-fn]
  IObjectiveProjectionSink
  (replace-world-objectives! [_ key rows]
    (replace-fn key rows))
  (read-world-objectives [_ key]
    (read-fn key)))

(defn fn-objective-projection-sink
  "Construct injected Stratum-compatible sink functions as a validated port."
  [{:keys [replace-fn read-fn] :as adapter}]
  (if (and (ifn? replace-fn) (ifn? read-fn))
    (r/ok (->FnObjectiveProjectionSink replace-fn read-fn))
    (r/err :objective-projection/invalid-sink-adapter
           {:adapter adapter})))

(def ObjectiveProjectionReceipt
  [:map {:closed true}
   [:projection-receipt/version [:= 1]]
   [:projection-receipt/id world/Sha256]
   [:projection-receipt/key world/Sha256]
   [:projection-receipt/projection-hash world/Sha256]
   [:projection-receipt/rows [:vector ObjectiveRow]]
   [:projection-receipt/status [:enum :unchanged :replaced]]
   [:projection-receipt/authority [:= :cache-only]]
   [:projection-receipt/proof? [:= false]]
   [:projection-receipt/readback? [:= true]]])

(defn- read-rows
  [sink key]
  (let [result
        (try
          (read-world-objectives sink key)
          (catch Throwable t
            (r/err :objective-projection/read-exception
                   {:message (.getMessage t)})))]
    (cond
      (r/err? result)
      (r/err :objective-projection/read-failed {:cause result})

      (not (r/ok? result))
      (r/err :objective-projection/non-result-read
             {:returned result})

      :else
      (let [rows (or (:ok result) [])]
        (if (and (vector? rows)
                 (every? objective-row? rows))
          (r/ok rows)
          (r/err :objective-projection/invalid-readback
                 {:key key :rows rows}))))))

(defn- write-rows!
  [sink key rows]
  (let [result
        (try
          (replace-world-objectives! sink key rows)
          (catch Throwable t
            (r/err :objective-projection/write-exception
                   {:message (.getMessage t)})))]
    (cond
      (r/ok? result) (r/ok :written)
      (r/err? result)
      (r/err :objective-projection/write-failed {:cause result})
      :else
      (r/err :objective-projection/non-result-write
             {:returned result}))))

(defn- projection-receipt
  [projection status]
  (let [unsigned
        {:projection-receipt/version 1
         :projection-receipt/key
         (:objective-projection/key projection)
         :projection-receipt/projection-hash
         (:objective-projection/hash projection)
         :projection-receipt/rows
         (:objective-projection/rows projection)
         :projection-receipt/status status
         :projection-receipt/authority :cache-only
         :projection-receipt/proof? false
         :projection-receipt/readback? true}]
    (assoc unsigned
           :projection-receipt/id (world/sha256 unsigned))))

(defn reconcile!
  "Idempotently synchronize one world projection and verify exact read-back.

   Sink remains disposable cache: receipt always says cache-only/proof false.
   Neither write success nor read-back can become transition/path/goal proof."
  [sink world-ref objectives]
  (cond
    (not (satisfies? IObjectiveProjectionSink sink))
    (r/err :objective-projection/invalid-sink {:sink sink})

    :else
    (let [projection-result (materialize world-ref objectives)]
      (if (r/err? projection-result)
        projection-result
        (let [projection (:ok projection-result)
              key (:objective-projection/key projection)
              desired (:objective-projection/rows projection)
              current-result (read-rows sink key)]
          (if (r/err? current-result)
            current-result
            (let [current (:ok current-result)
                  status (if (= current desired) :unchanged :replaced)
                  write-result
                  (if (= :unchanged status)
                    (r/ok :not-needed)
                    (write-rows! sink key desired))]
              (if (r/err? write-result)
                write-result
                (let [readback-result
                      (if (= :unchanged status)
                        current-result
                        (read-rows sink key))]
                  (if (r/err? readback-result)
                    readback-result
                    (if (not= desired (:ok readback-result))
                      (r/err :objective-projection/readback-mismatch
                             {:expected desired
                              :actual (:ok readback-result)})
                      (let [receipt
                            (projection-receipt projection status)]
                        (if (m/validate ObjectiveProjectionReceipt receipt)
                          (r/ok receipt)
                          (r/err :objective-projection/invalid-receipt
                                 {:receipt receipt
                                  :explain
                                  (m/explain
                                   ObjectiveProjectionReceipt
                                   receipt)}))))))))))))))
