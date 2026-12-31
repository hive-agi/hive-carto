;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.merge-gate
  "Action Algebra — the merge GATE: compose an A0 structural-merge preview
   (`merge/plan-merge`) with a B0 behaviour verdict (`verify/classify`) into one
   merge decision (CARTO-RBT-A2). An auto-merge may advance a ref only when the
   behaviour oracle agrees; otherwise it is held for review or blocked.

   `gate-decision` is the PURE composition (this file). The effectful half —
   apply the merged patch on an EPHEMERAL byte-snapshot scratch, run the oracle,
   roll back — produces the `verdict` it consumes and lands in a later step.

   Rationale — why structural commute? is not sufficient: an earlier design decision."
  (:require [malli.core :as m]
            [hive-carto.artisan.action-algebra.merge :as merge]))

(defn gate-decision
  "Combine an A0 `merge-result` (`merge/plan-merge` output) with a B0 behaviour
   `verdict` (`verify/classify` over the merged patch's impact, or nil when the
   oracle has not been run) into a final PURE merge decision:

     {:decision :ready    :merged-patch p :base id :verification v}
       — auto-mergeable AND behaviour preserved / not-required. The ONLY
         decision an automatic ref-advance may act on.
     {:decision :review   :base id :verification v}
       — auto-mergeable but behaviour UNVERIFIED (:abstain / no verdict). Held,
         loud — never silently merged.
     {:decision :blocked  :base id :verification v}
       — auto-mergeable but behaviour DIVERGENT. Refused.
     {:decision :conflict :base id :conflicts [...]}
       — structural conflict; there is no merged patch to verify.
     {:decision :no-base  :status s}
       — disjoint roots / unknown tip; nothing to merge."
  [merge-result verdict]
  (case (:status merge-result)
    :auto
    (let [base (:base merge-result)
          vd   (:verdict verdict)]
      (cond
        (contains? #{:verified :not-required} vd)
        {:decision :ready :merged-patch (:merged-patch merge-result)
         :base base :verification verdict}

        (= :divergent vd)
        {:decision :blocked :base base :verification verdict}

        :else ;; :abstain, or no verdict (oracle not run)
        {:decision :review :base base :verification verdict}))

    :conflict
    {:decision :conflict :base (:base merge-result)
     :conflicts (:conflicts merge-result)}

    ;; :disjoint-roots / :unknown-tip
    {:decision :no-base :status (:status merge-result)}))

(defn ready?
  "True iff the gate decision permits an automatic ref-advance."
  [decision]
  (= :ready (:decision decision)))

;; =============================================================================
;; Contracts
;; =============================================================================

(def Verdict
  "A behaviour verdict as the gate reads it: only `:verdict` matters, and an
   unknown or absent verdict is held for review. nil = oracle not run."
  [:maybe [:map [:verdict {:optional true}
                 [:enum :verified :not-required :divergent :abstain]]]])

(def Decision
  "The gate's answer, one map per :decision."
  [:multi {:dispatch :decision}
   [:ready [:map [:decision [:= :ready]] [:merged-patch :any] [:base :any] [:verification Verdict]]]
   [:review [:map [:decision [:= :review]] [:base :any] [:verification Verdict]]]
   [:blocked [:map [:decision [:= :blocked]] [:base :any] [:verification Verdict]]]
   [:conflict [:map [:decision [:= :conflict]] [:base :any] [:conflicts :any]]]
   [:no-base [:map [:decision [:= :no-base]] [:status :any]]]])

;; The merge input is what the body READS (:status, :base, :merged-patch,
;; :conflicts), not the full `merge/MergeResult`: callers and tests hand the
;; gate partial results, and any :status outside :auto/:conflict reads :no-base.
(m/=> gate-decision [:=> [:cat [:map {:gen/schema merge/MergeResult} [:status :keyword]] Verdict]
                     Decision])
(m/=> ready? [:=> [:cat [:maybe :map]] :boolean])
