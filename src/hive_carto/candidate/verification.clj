;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.candidate.verification
  "Read-only verification of one materialized preview.

   The selected path is materialized as a single patch on the disposable
   overlay; the verification ladder runs against the files it touched, the
   objectives are RE-MEASURED against the rebuilt graph rather than restating
   the prediction, and the reprojection is compared to the path's declared
   target world. A world that does not reproduce is :owed, never :complete,
   and an :owed reprojection abstains instead of reporting a verdict."
  (:require [hive-carto.artisan.carto.kernel.patch :as patch]
            [hive-carto.candidate.objective :as objective]
            [hive-carto.candidate.observe :as observe]
            [hive-carto.candidate.preview :as preview]
            [hive-carto.cartography.verify.rungs :as rungs]
            [hive-dsl.result :as r]))

;;; ---------------------------------------------------------------------------
;;; L0 — pure projections
;;; ---------------------------------------------------------------------------

(defn reprojection-receipt
  "Bind the reprojection to the target world, or declare what diverged."
  [target observed]
  (let [owed (cond-> []
               (not= (get-in observed [:world/source :snapshot/hash])
                     (get-in target [:world/source :snapshot/hash]))
               (conj :source)

               (not= (get-in observed [:world/carto :snapshot/hash])
                     (get-in target [:world/carto :snapshot/hash]))
               (conj :carto)

               (not= (:world/basis-hash observed) (:world/basis-hash target))
               (conj :basis))]
    (cond-> {:reprojection/world-basis-hash (:world/basis-hash target)
             :reprojection/source-hash
             (get-in target [:world/source :snapshot/hash])
             :reprojection/carto-hash
             (get-in target [:world/carto :snapshot/hash])
             :reprojection/status (if (seq owed) :owed :complete)}
      (seq owed) (assoc :reprojection/owed (vec owed)))))

(defn ladder-evidence
  "Project a LadderReport into per-rung evidence bound to `target`. A rung that
   did not run abstains; it never reads as clean."
  [target report]
  (into []
        (map (fn [{:keys [key status]}]
               {:evidence/rung key
                :evidence/status (case status
                                   :ok :verified
                                   :fail :refuted
                                   :abstain)
                :evidence/world-basis-hash (:world/basis-hash target)
                :evidence/source (:world/carto target)}))
        (:reports report)))

(defn evidence->path-status
  "Verified when a rung discharged and none refuted; refutation dominates."
  [evidence]
  (let [statuses (map :evidence/status evidence)]
    (cond
      (some #{:refuted} statuses) :refuted
      (some #{:verified} statuses) :verified
      :else :abstain)))

(defn path-patch
  "The whole selected path as one patch, in edge order."
  [selected-path]
  (apply patch/concat-patch (mapv :edge/patch (:path/edges selected-path))))

(defn evaluated-for
  "The evaluation the selected path declares itself bound to."
  [evaluations partition-id]
  (some #(when (= partition-id (get-in % [:preview/layout :partition/id])) %)
        evaluations))

;;; ---------------------------------------------------------------------------
;;; L1 — measurement
;;; ---------------------------------------------------------------------------

(defn measured-objectives
  "Re-measure objectives against the REBUILT graph, so `actual` is a fresh
   measurement rather than the prediction restated."
  [target evaluated graph config evidence]
  (if (nil? evaluated)
    (r/err :verification/unbound-partition)
    (let [layout (get-in evaluated [:preview/layout :partition/layout])
          result (objective/evaluate target graph layout
                                     (assoc config :baseline-assignment layout)
                                     evidence)]
      (if (r/err? result)
        result
        (r/ok (observe/rebind-metric-sources
               target (:objective/vector (:ok result))))))))

;;; ---------------------------------------------------------------------------
;;; L2 — port adapter
;;; ---------------------------------------------------------------------------

(defrecord LadderPreviewVerifier [scope observer graph-fn]
  preview/IPreviewVerifier
  (verify-path [_ {:preview/keys [config evaluations selected-path]}]
    (let [target (:path/target selected-path)
          basis (observe/world-basis (:path/source selected-path))
          partition-id (get-in selected-path
                               [:path/value :preview/partition-id])
          evaluated (evaluated-for evaluations partition-id)]
      (if (nil? basis)
        (r/err :verification/unbound-observation-basis
               {:path-id (:path/id selected-path)})
        (r/let-ok [observation (observe/observe-patch!
                                observer (path-patch selected-path) basis)]
          (let [files (:observation/files observation)
                report (rungs/run-ladder {:scope scope
                                          :paths (vec (sort files))})
                evidence (ladder-evidence target report)
                receipt (reprojection-receipt
                         target (:observation/world observation))
                actual (measured-objectives
                        target evaluated (graph-fn)
                        (:preview/objective-options config)
                        (:preview/evidence config))]
            (cond
              (empty? evidence)
              (r/err :verification/empty-ladder {:scope scope})

              (r/err? actual)
              (r/err :verification/actual-objectives-unmeasurable
                     {:cause actual})

              :else
              (let [status (if (= :complete (:reprojection/status receipt))
                             (evidence->path-status evidence)
                             :abstain)]
                (r/ok
                 {:verification/reprojection receipt
                  :verification/evidence evidence
                  :verification/actual (:ok actual)
                  :verification/path-status status
                  :verification/goal-status status
                  :verification/detail
                  {:overlay/materialized? true
                   :overlay/status (get-in observation
                                           [:observation/receipt
                                            :overlay/status])
                   :overlay/files (vec files)
                   :ladder/rungs (mapv :evidence/rung evidence)}})))))))))
