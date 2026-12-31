;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.candidate.certified-action
  "Strict search-only admission of an Action Algebra plan as a candidate edge.

   Manual commit policy may record an abstention; candidate search may not use
   one as a graph edge. Admission requires a lawful executable plan, a
   discharged existing Carto certificate and a strict behaviour verdict.
   Only transition assurance is established here."
  (:require [hive-carto.artisan.action-algebra.verify :as behavior]
            [hive-carto.cartography.verify.certificate :as certificate]
            [hive-carto.cartography.verify.schema :as verify-schema]
            [hive-contracts.candidate.world :as world]
            [hive-dsl.result :as r]
            [malli.core :as m]
            [hive-carto.artisan.action-algebra.contract :as contract]))

(def BehaviorVerdict
  [:map
   [:verdict [:enum :verified :not-required :abstain :divergent]]
   [:required? :boolean]])

(def CertifiedAction
  "An admissible, proof-carrying transition between two exact worlds."
  [:map {:closed true}
   [:edge/id world/Sha256]
   [:edge/source world/WorldRef]
   [:edge/target world/WorldRef]
   [:edge/action :any]
   [:edge/patch :any]
   [:edge/patch-digest world/Sha256]
   [:edge/certificate verify-schema/Certificate]
   [:edge/behavior BehaviorVerdict]
   [:edge/reversible? :boolean]
   [:edge/assurance world/Assurance]])

(def ^:private certificate-valid? (m/validator verify-schema/Certificate))
(def ^:private behavior-valid? (m/validator BehaviorVerdict))
(def ^:private certified-action-valid? (m/validator CertifiedAction))

(defn certified-action?
  "Total predicate, including source/target seal verification."
  [x]
  (and (certified-action-valid? x)
       (world/world-ref? (:edge/source x))
       (world/world-ref? (:edge/target x))))

(defn- world-error
  [side result]
  (r/err (keyword "certified-action" (str (name side) "-world-invalid"))
         {:side side :cause result}))

(defn admit
  "Admit an AA `plan-result` as a strict candidate edge.

   Input keys:
     :plan-result    Result returned by action-algebra.core/plan
     :certificate    existing Carto certificate for its patch
     :behavior       action-algebra.verify classification
     :required-tier  requested minimum tier
     :source-world / :target-world sealed WorldRefs
     :evidence-provenance  provenance of the contracts the behavioural oracle
                    sampled FROM, or nil when nothing was sampled

   Inferred evidence may INFORM this verdict but never DISCHARGE one: the
   certificate is CAPPED by its evidence kind BEFORE the tier gate, so a
   shortfall is refused as :tier-shortfall rather than silently downgraded."
  [{:keys [plan-result certificate behavior required-tier
           source-world target-world evidence-provenance]}]
  (cond
    (not (or (r/ok? plan-result) (r/err? plan-result)))
    (r/err :certified-action/invalid-plan-result
           {:returned plan-result})

    (r/err? plan-result)
    (r/err :certified-action/plan-rejected
           {:cause plan-result})

    :else
    (let [verdict (:ok plan-result)
          certificate (cond-> certificate
                        (and (map? certificate) (some? evidence-provenance))
                        (contract/cap-certificate evidence-provenance))
          source-check (world/verify-world source-world)
          target-check (world/verify-world target-world)]
      (cond
        (not (true? (get-in verdict [:law :ok?])))
        (r/err :certified-action/law-rejected
               {:law (:law verdict)})

        (not (and (= :compiled (:patch-status verdict))
                  (true? (get-in verdict [:consequence :executable?]))
                  (some? (:patch verdict))))
        (r/err :certified-action/non-executable
               {:patch-status (:patch-status verdict)
                :consequence (:consequence verdict)})

        (not (certificate-valid? certificate))
        (r/err :certified-action/invalid-certificate
               {:certificate certificate
                :explain (m/explain verify-schema/Certificate certificate)})

        (= :refuted (:verdict certificate))
        (r/err :certified-action/certificate-refuted
               {:certificate certificate})

        (= :needs-review (:verdict certificate))
        (r/err :certified-action/certificate-needs-review
               {:certificate certificate})

        (= :unknown (:verdict certificate))
        (r/err :certified-action/certificate-unknown
               {:certificate certificate})

        (not (contains? certificate/tier-rank required-tier))
        (r/err :certified-action/invalid-required-tier
               {:required-tier required-tier})

        (not (certificate/discharged? certificate required-tier))
        (r/err :certified-action/tier-shortfall
               {:required-tier required-tier
                :actual-tier (:tier certificate)
                :verdict (:verdict certificate)
                :evidence-provenance evidence-provenance})

        (not (behavior-valid? behavior))
        (r/err :certified-action/invalid-behavior-verdict
               {:behavior behavior})

        (and (not (behavior/gate-ok? behavior))
             (= :abstain (:verdict behavior)))
        (r/err :certified-action/behavior-abstain
               {:behavior behavior})

        (and (not (behavior/gate-ok? behavior))
             (= :divergent (:verdict behavior)))
        (r/err :certified-action/behavior-refuted
               {:behavior behavior})

        (r/err? source-check)
        (world-error :source source-check)

        (r/err? target-check)
        (world-error :target target-check)

        (= (:world/hash source-world) (:world/hash target-world))
        (r/err :certified-action/no-transition
               {:world-hash (:world/hash source-world)})

        :else
        (let [patch-digest (world/sha256 (:patch verdict))
              edge
              {:edge/id (world/sha256
                         [(:world/hash source-world)
                          (:world/hash target-world)
                          patch-digest
                          (:action verdict)])
               :edge/source source-world
               :edge/target target-world
               :edge/action (:action verdict)
               :edge/patch (:patch verdict)
               :edge/patch-digest patch-digest
               :edge/certificate certificate
               :edge/behavior behavior
               :edge/reversible? (boolean (:reversible? verdict))
               :edge/assurance (assoc world/default-assurance
                                      :transition :verified)}]
          (if (certified-action? edge)
            (r/ok edge)
            (r/err :certified-action/invalid-edge
                   {:edge edge
                    :explain (m/explain CertifiedAction edge)})))))))
