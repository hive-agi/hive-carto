;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.candidate.enumeration
  "Production adapters for the enumeration half of a preview: where an action's
   territory facts come from, how its structural evidence is earned, and which
   world it actually leads to.

   Nothing here proves anything on its own. The context resolver reads the live
   Carto projection through the shipped AA boundary, the evidence source and the
   target world source hand back what ONE overlay materialization measured, and
   the behaviour verifier abstains rather than passing.

   Every observation is keyed by the world the transition departs from, so a
   request that names no sealed source world is refused rather than observed."
  (:require [hive-carto.artisan.action-algebra.action :as aa-action]
            [hive-carto.artisan.action-algebra.resolve-ctx :as resolve-ctx]
            [hive-carto.candidate.action-source :as action-source]
            [hive-carto.candidate.move :as move]
            [hive-carto.candidate.observe :as observe]
            [hive-contracts.candidate.world :as world]
            [hive-dsl.result :as r]))

;;; ---------------------------------------------------------------------------
;;; L0 — pure projections
;;; ---------------------------------------------------------------------------

(def context-request #'move/context-request)

(defn leaf-evidence
  "Evidence bundle for one leaf. The iso verdict is a property of the WHOLE
   transition, so it is labelled patch-wide rather than passed off as a
   leaf-local measurement."
  [iso-result patch-digest]
  {:iso iso-result
   :evidence {:iso/scope :patch
              :iso/patch-digest patch-digest}}) 

 (defn request-basis
  "Observation basis for a certification request: the `:world/hash` of the world
   the transition departs from, or nil when the request names no sealed source
   world."
  [request]
  (observe/world-basis (:request/source-world request)))

;;; ---------------------------------------------------------------------------
;;; L1 — port adapters
;;; ---------------------------------------------------------------------------

(defrecord CartoActionContextResolver [scope]
  action-source/IActionContextResolver
  (resolve-action-context [_ _source-world move]
    (let [action (:move/action move)]
      (if-not (aa-action/action? action)
        (r/err :enumeration/invalid-proposal-action {:action action})
        (r/ok (resolve-ctx/resolve-ctx (context-request action scope)))))))

(defrecord ObservedPatchEvidenceSource [observer]
  action-source/IPatchEvidenceSource
  (evidence-for-leaf [_ request _leaf-patch]
    (let [patch (get-in request [:request/plan :patch])
          basis (request-basis request)
          move-id (get-in request [:request/move :move/id])]
      (cond
        (nil? patch)
        (r/err :enumeration/plan-without-patch {:move-id move-id})

        (nil? basis)
        (r/err :enumeration/unbound-observation-basis {:move-id move-id})

        :else
        (r/let-ok [observation (observe/observe-patch! observer patch basis)]
          (r/ok (leaf-evidence (:observation/iso observation)
                               (world/sha256 patch))))))))

(defrecord AbstainingBehaviorVerifier []
  action-source/IBehaviorVerifier
  (verify-transition [_ _request]
    nil)) 

 (defrecord ObservedTargetWorldSource [observer]
  action-source/ITargetWorldSource
  (observed-target [_ request patch]
    (let [basis (request-basis request)
          move-id (get-in request [:request/move :move/id])]
      (cond
        (nil? patch)
        (r/err :enumeration/plan-without-patch {:move-id move-id})

        (nil? basis)
        (r/err :enumeration/unbound-observation-basis {:move-id move-id})

        :else
        (r/let-ok [observation (observe/observe-patch! observer patch basis)]
          (r/ok (:observation/world observation)))))))

;;; ---------------------------------------------------------------------------
;;; L2 — composition
;;; ---------------------------------------------------------------------------

(defrecord ObservedBehaviorVerifier [observer]
  action-source/IBehaviorVerifier
  (verify-transition [_ request]
    (let [patch (get-in request [:request/plan :patch])
          basis (request-basis request)
          observation (when (and patch basis)
                        (observe/observe-patch! observer patch basis))]
      (when (r/ok? observation)
        (get-in observation [:ok :observation/behavior])))))

(defn enumeration-ports
  "The enumeration half of the preview port set. The behaviour verifier is the
   real oracle run against the materialized preview; when it cannot sample, it
   returns nil and AA classifies that as an abstention — never as agreement.
   The target world source observes; it never predicts."
  [scope observer]
  {:context-resolver (->CartoActionContextResolver scope)
   :patch-evidence-source (->ObservedPatchEvidenceSource observer)
   :behavior-verifier (->ObservedBehaviorVerifier observer)
   :target-world-source (->ObservedTargetWorldSource observer)})
