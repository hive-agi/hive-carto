;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.candidate.mallify.core
  "Pure planning core of the mallify driver: abstention-queue rows + observed
   calls -> law-gated install-contract plans, partitioned into what can be
   applied, what was refused, and what stays abstained.

   PURE over injected facts and collaborators: `ctx-fn` (qn -> resolve-ctx map
   carrying :contract/target) and `plan-fn` (action, ctx -> aa/plan Result)
   arrive from the boundary; nothing here touches disk, KG or vars."
  (:require [hive-carto.artisan.action-algebra.infer :as infer]
            [hive-dsl.result :as r]
            [malli.core :as m]))

(def PlannedInstall
  "One install-contract plan that compiled and passed the law gate."
  [:map {:closed false}
   [:mallify/qn :string]
   [:mallify/law-ok? [:maybe :boolean]]
   [:mallify/reversible? [:maybe :boolean]]
   [:mallify/patch :any]
   [:mallify/inverse :any]])

(def PlanReport
  "What a mallify planning pass learned: appliable plans, typed refusals, and
   the qns still unable to speak (with why)."
  [:map {:closed false}
   [:mallify/targets [:vector :string]]
   [:mallify/planned [:vector PlannedInstall]]
   [:mallify/refused [:vector [:map {:closed false} [:mallify/qn :string]]]]
   [:mallify/abstained :map]])

(defn select-targets
  "Top `top` uncontracted qns of an abstention-map `queue`, queue order kept.
   The queue is already ranked strongest-blocker first; contracted rows are
   dropped defensively."
  [queue top]
  (into []
        (comp (remove :density/contracted?)
              (map :density/qn)
              (filter string?)
              (take (max 0 (long (or top 0)))))
        queue))

(defn- plan-one
  "Fold `qn`'s inferred action through `ctx-fn`/`plan-fn` into the report.

   A planned row records the action's PROVENANCE, because what capped the
   certificate is part of what the row claims and a consequence computed from
   the row alone would otherwise have to guess it."
  [report qn action ctx-fn plan-fn]
  (let [ctx (r/rescue nil (ctx-fn qn))
        res (r/rescue (r/err :mallify/plan-threw {:qn qn})
              (plan-fn action ctx))]
    (if (r/ok? res)
      (let [ok (:ok res)]
        ;; A verdict whose lowering produced no patch is NOT a planned
        ;; install: `aa/plan` reports the law gate on the ok path even when
        ;; compilation needed facts it could not see. Counting it as planned
        ;; would claim an install that can never execute.
        (if (nil? (:patch ok))
          (update report :mallify/refused conj
                  {:mallify/qn qn
                   :error :mallify/no-patch
                   :mallify/law-ok? (get-in ok [:law :ok?])
                   :mallify/patch-status (:patch-status ok)})
          (update report :mallify/planned conj
                  {:mallify/qn qn
                   :mallify/law-ok? (get-in ok [:law :ok?])
                   :mallify/reversible? (:reversible? ok)
                   :mallify/provenance (:provenance action)
                   :mallify/patch (:patch ok)
                   :mallify/inverse (:inverse ok)})))
      (update report :mallify/refused conj
              (merge {:mallify/qn qn} (select-keys res [:error]) (dissoc res :ok))))))

(defn runtime-actions
  "Actions for `targets` from OBSERVED calls — the default evidence source.

   A target the workload never invoked abstains with `:no-calls`; nothing is
   guessed from an absence. `opts` carries `:exercised`, `:refused` and
   `:world-hash`."
  [targets {:keys [exercised refused world-hash]}]
  (let [observed (select-keys (or exercised {}) targets)
        missing  (into {}
                       (comp (remove (set (keys observed)))
                             (map (fn [qn] [qn {:reason :no-calls}])))
                       targets)
        inferred (infer/infer-actions observed {:refused refused
                                                :world-hash world-hash})]
    (update inferred :infer/abstained #(merge missing %))))

(defn mallify-plan
  "Plan installs for every target the evidence supports.

   `facts`:
     :queue      abstention-map queue rows (ranked)
     :top        how many uncontracted rows become targets
     :exercised  {qn [Call ...]} from the workload port
     :refused    purity refusals ({qn err}) — outrank any inference, per
                 `infer/infer-actions`
     :world-hash world the calls were observed in
     :ctx-fn     qn -> plan ctx (:contract/target resolved facts)
     :plan-fn    action, ctx -> Result of the action plan
     :actions-fn targets, opts -> {:infer/actions :infer/abstained}; the
                 EVIDENCE seam, defaulting to `runtime-actions`

   Where the actions come from is the only thing that varies between evidence
   kinds: derived contracts and observed calls both arrive here as Actions and
   are planned identically. Anything a target cannot be given an action for
   stays a first-class abstention with its reason."
  [{:keys [queue top exercised refused world-hash ctx-fn plan-fn actions-fn]}]
  (let [targets  (select-targets queue (or top (count queue)))
        inferred ((or actions-fn runtime-actions)
                  targets
                  {:exercised exercised :refused refused :world-hash world-hash})]
    (reduce-kv
     (fn [report qn action] (plan-one report qn action ctx-fn plan-fn))
     {:mallify/targets targets
      :mallify/planned []
      :mallify/refused []
      :mallify/abstained (or (:infer/abstained inferred) {})}
     (into (sorted-map) (:infer/actions inferred)))))

(m/=> select-targets [:=> [:cat [:sequential :map] [:maybe :int]] [:vector :string]])
(m/=> mallify-plan [:=> [:cat :map] PlanReport])
