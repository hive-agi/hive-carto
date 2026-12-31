;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.candidate.mallify.static.evidence
  "The static fixpoint as an EVIDENCE SOURCE for the contract-install loop.

   `infer/infer-actions` folds OBSERVED calls into installable
   `:action/install-contract` values. This namespace folds DERIVED contracts
   into the same shape, so one install path serves both kinds of evidence and
   neither knows the other exists.

   Two consequences follow from deriving rather than observing:

     - No workload. A contract is available for a function nothing invoked.
     - No purity gate. Nothing is wrapped or called, so an effectful subject
       — which the runtime path must refuse before instrumenting it — is
       ordinary input here.

   Evidence is capped at `:none` by `contract/max-discharge-tier`, so an
   installed static contract discharges no certificate tier on its own."
  (:require [hive-carto.artisan.action-algebra.contract :as contract]
            [hive-carto.artisan.action-algebra.infer :as infer]
            [hive-carto.candidate.mallify.static.provider :as provider]
            [hive-carto.candidate.mallify.static.rules :as rules]
            [malli.core :as m]))

(def abstain-reason
  "Why a target the sweep derived no contract for abstains."
  :static/not-inferable)

(defn evidence
  "An `infer/infer-contract` ok-value carrying `schema` as static evidence.

   `:infer/samples` is 0 and says so: a derivation rests on source shape, not
   on observed values, and reporting a sample count it never took would make
   the two evidence kinds look interchangeable."
  [schema]
  {:infer/schema     schema
   :infer/provenance (contract/inferred-static provider/source-id)
   :infer/samples    0})

(defn scope-evidence
  "`{qn-string -> evidence}` for every contract the sweep derives under `roots`
   that the source does not already declare.

   `contracts-fn` is root -> `{qn schema}`, defaulting to the static sweep; it
   is the seam a test or a cached index substitutes for a real tree walk."
  ([roots] (scope-evidence roots {}))
  ([roots {:keys [rule-set contracts-fn]}]
   (let [f (or contracts-fn
               (fn [root] (provider/scope-contracts root (or rule-set rules/sound-rules))))]
     (reduce (fn [acc root]
               (reduce-kv (fn [m qn schema] (assoc m (str qn) (evidence schema)))
                          acc
                          (or (f root) {})))
             {}
             roots))))

(defn actions
  "`{:infer/actions {qn Action} :infer/abstained {qn reason}}` for `targets`,
   in the shape `infer/infer-actions` returns.

   A target the sweep derived nothing for abstains with `abstain-reason`
   rather than vanishing, so a caller sees what it still cannot say. `opts`
   goes to `scope-evidence`."
  ([roots targets] (actions roots targets {}))
  ([roots targets opts]
   (let [ev (scope-evidence roots opts)]
     (reduce (fn [acc qn]
               (if-let [e (get ev (str qn))]
                 (assoc-in acc [:infer/actions qn] (infer/contract-action qn e))
                 (assoc-in acc [:infer/abstained qn] {:reason abstain-reason})))
             {:infer/actions {} :infer/abstained {}}
             targets))))

(defn actions-fn
  "An `actions`-shaped collaborator bound to `roots`, ignoring the observed
   calls the runtime path would pass. Plugs the static sweep into any caller
   that folds evidence through an `infer/infer-actions` signature."
  ([roots] (actions-fn roots {}))
  ([roots opts]
   (fn static-actions
     ([targets] (actions roots targets opts))
     ([targets _opts] (actions roots targets opts)))))

(defn file-index
  "`{qn-string -> file}` across `roots`. Earlier roots win on a collision."
  [roots]
  (reduce (fn [acc root] (merge (provider/scope-file-index root) acc)) {} roots))

(defn with-source-fallback
  "`ctx-fn` augmented to place a subject the carto index could not.

   AUGMENTS rather than replaces: whatever the index knows — callers, tier,
   related memories — is kept, and only `:contract/target` is filled in, and
   only when the index left it unresolved. A tree that was never scanned is
   exactly the case the static path exists for, and refusing to install there
   because no index happens to exist would be refusing on the strength of a
   cache rather than of the source."
  [ctx-fn roots]
  (let [index (file-index roots)]
    (fn [qn]
      (let [ctx (or (try (ctx-fn qn) (catch Throwable _ nil)) {})]
        (if (= :ready (get-in ctx [:contract/target :status]))
          ctx
          (if-let [file (get index (str qn))]
            (-> ctx
                (assoc :contract/target
                       {:status :ready :file file :require {:ns "malli.core"}})
                (assoc-in [:file-of qn] file))
            ctx))))))

(m/=> evidence       [:=> [:cat :any] :map])
(m/=> scope-evidence [:function
                      [:=> [:cat [:sequential :any]] :map]
                      [:=> [:cat [:sequential :any] :map] :map]])
(m/=> actions        [:function
                      [:=> [:cat [:sequential :any] [:sequential :any]] :map]
                      [:=> [:cat [:sequential :any] [:sequential :any] :map] :map]])
