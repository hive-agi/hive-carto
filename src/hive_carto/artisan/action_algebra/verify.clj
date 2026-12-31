;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.verify
  "Honest behaviour-preservation verdict for Action commits/merges (CARTO-RBT-B0).

   PURE classification: given an Action + the Result from
   `carto-editing.behavior-iso/verify-iso-and-behavior` (or nil when the oracle
   was not run / threw), `classify` returns one of four verdicts. The effectful
   run (snapshot -> apply -> verify) lives in `commit!` and the merge gate
   (CARTO-RBT-A2); they call `classify`, then apply their own block-vs-warn
   policy.

   Rationale — why ABSTAIN ≠ green, why block only on :divergent: an earlier design decision + its D2-resolution refinement."
  (:require [hive-dsl.result :as r]
            [hive-carto.artisan.action-algebra.action :as action]
            [malli.core :as m]))

(def behavior-preserved-law
  "The law-id whose presence in an Action's law set means the refactor must be
   observably behaviour-preserving."
  :law/behavior-preserved)

(defn requires-behavior-preserved?
  "True iff the Action's law set includes `:law/behavior-preserved`
   (rename-symbol, inline-form, move-form, extract-effect-to-boundary).
   make-pure intentionally omits it — it changes behaviour at the seam by
   design, so demanding pre==post there would be a FALSE failure."
  [action]
  (boolean (some #(= behavior-preserved-law %) (action/laws-for action))))

(m/=> requires-behavior-preserved? [:=> [:cat [:maybe :map]] :boolean])

(defn classify-required
  "Honest verdict for a `verify-result` (the Result from
   `biso/verify-iso-and-behavior`, or nil) ASSUMING behaviour preservation is
   required. This is the merge case — a merge of refactors must preserve
   behaviour, with no per-verb exemption — and the shared core of `classify`.

   `:verdict` is one of :verified / :abstain / :divergent (never :not-required):
     :verified  — sampled, equivalent, nothing unsamplable, and the structural
                  leg DECIDED.
     :abstain   — UNVERIFIED: oracle not run (nil), could not COMPLETE
                  (e.g. :iso/budget-exhausted), :skipped (no samples), partially
                  unsamplable, or behaviour-equivalent over a structural leg that
                  abstained (:verify-inconclusive?). LOUD, never green.
     :divergent — oracle CONFIRMED a fault: a sampled behaviour divergence, a
                  broken call graph (:iso-broken), or the baseline-free
                  broken-edge/missing-require bags that an absent pre-graph
                  still proves (:iso/pre-graph-unavailable as an r/err).

   A CONFIRMED behavioural divergence outranks a structural abstention — it
   arrives as an r/err and never reaches the ok branch — so an iso leg that
   could not decide suppresses nothing it could have caught."
  [verify-result]
  (let [req {:required? true}]
    (cond
      (nil? verify-result)
      (merge req {:verdict :abstain :behavior :not-run
                  :detail "behaviour oracle did not run — UNVERIFIED"})

      (r/err? verify-result)
      (let [cat (:error verify-result)]
        (cond
          ;; CONFIRMED faults — the oracle RAN and found a real problem.
          (= cat :behavior/divergent)
          (merge req {:verdict :divergent :behavior :divergent :error cat
                      :faults  (:divergences verify-result)
                      :detail  "sampled behaviour diverged pre vs post"})

          (= cat :iso/not-isomorphic)
          (merge req {:verdict :divergent :behavior :iso-broken :error cat
                      :faults  (or (:missing-edges verify-result) verify-result)
                      :detail  "call-graph isomorphism broke"})

          ;; An ABSENT pre-graph makes the pre-vs-post diff unprovable, but the
          ;; baseline-free checks still ran: `verify-iso` only errs with this
          ;; category when :broken-edges or :missing-requires is non-empty.
          (= cat :iso/pre-graph-unavailable)
          (merge req {:verdict :divergent :behavior :iso-broken :error cat
                      :faults  (or (seq (concat (:broken-edges verify-result)
                                                (:missing-requires verify-result)))
                                   verify-result)
                      :detail  "pre-refactor baseline absent; baseline-free checks confirmed broken edges or missing requires"})

          ;; INCOMPLETION — oracle could not finish (e.g. :iso/budget-exhausted)
          ;; => ABSTAIN, never a confirmed fault.
          :else
          (merge req {:verdict :abstain :behavior :incomplete :error cat
                      :detail  (str "oracle could not complete (" cat ") — UNVERIFIED")})))

      :else ;; r/ok
      (let [v   (:ok verify-result)
            be  (:behavior-equivalent? v)
            uns (seq (:unsamplable v))]
        (cond
          ;; The behavioural leg ran, but the STRUCTURAL leg abstained. Equivalent
          ;; outputs over an uncompared call graph are not a verified transition.
          (:verify-inconclusive? v)
          (merge req {:verdict :abstain :behavior :incomplete
                      :error   (:iso-abstention v)
                      :detail  (str "behaviour sampled, but the structural leg could not decide ("
                                    (:iso-abstention v) ") — UNVERIFIED")})

          (and (true? be) (not uns))
          (merge req {:verdict :verified :behavior :equivalent
                      :samples-run (:samples-run v)
                      :detail "behaviour sampled and equivalent"})

          (true? be) ;; equivalent on what ran, but some anchors had no samples
          (merge req {:verdict :abstain :behavior :partial
                      :unsamplable (vec uns)
                      :detail "equivalent on sampled qns but some anchors unsamplable — UNVERIFIED in part"})

          :else ;; :skipped (no samples / no pre-bindings) or anything unexpected
          (merge req {:verdict :abstain :behavior (or be :skipped)
                      :detail "structural ok but behaviour not sampled — UNVERIFIED"}))))))

(def VerifyResult
  "The Result of `biso/verify-iso-and-behavior` (an r/ok or r/err map), or nil
   when the oracle was not run or threw. The generator draws one
   representative per branch of `classify-required`."
  [:maybe {:gen/elements
           [nil
            {:error :behavior/divergent :divergences [{:qn "a/f"}]}
            {:error :iso/not-isomorphic :missing-edges [["a/f" "a/g"]]}
            {:error :iso/not-isomorphic}
            {:error :iso/pre-graph-unavailable :broken-edges [["a/f" "a/g"]]}
            {:error :iso/pre-graph-unavailable}
            {:error :iso/budget-exhausted :budget-ms 1}
            {:ok {:behavior-equivalent? true :verify-inconclusive? true :iso-abstention :iso/no-graph}}
            {:ok {:behavior-equivalent? true :samples-run 3 :unsamplable []}}
            {:ok {:behavior-equivalent? true :samples-run 2 :unsamplable [{:qn "a/g"}]}}
            {:ok {:behavior-equivalent? :skipped}}
            {:ok {}}]}
   :map])

(def BehaviorVerdict
  "The honest behaviour verdict `classify` and `classify-required` return.
   `:behavior` echoes the oracle's own tag where one exists (the ok branch's
   `:behavior-equivalent?` when it is neither true nor nil), so it is any
   non-nil value; `:error` echoes the oracle's error category or its
   `:iso-abstention`, which may be nil."
  [:map
   [:verdict [:enum :verified :abstain :divergent :not-required]]
   [:required? :boolean]
   [:detail :string]
   [:behavior {:optional true} [:fn {:gen/elements [:not-run :divergent :iso-broken :incomplete :equivalent :partial :skipped]} some?]]
   [:error {:optional true} :any]
   [:faults {:optional true} :any]
   [:samples-run {:optional true} :any]
   [:unsamplable {:optional true} [:vector :any]]])

(def RequiredVerdict
  "`classify-required` never answers :not-required and always marks the
   verdict as required."
  [:and BehaviorVerdict
   [:map [:verdict [:enum :verified :abstain :divergent]] [:required? [:= true]]]])

(m/=> classify-required [:=> [:cat VerifyResult] RequiredVerdict])

(defn classify
  "Honest behaviour verdict for `action` given `verify-result` — the Result
   returned by `biso/verify-iso-and-behavior` (or nil when verification was not
   run / threw).

   Returns a map with `:verdict` one of:
     :not-required — verb does not require behaviour preservation (make-pure).
     :verified     — required, sampled, equivalent, nothing unsamplable.
     :abstain      — required, but behaviour UNVERIFIED: skipped (no samples),
                     partially unsamplable, oracle not run, OR the oracle could
                     not COMPLETE (e.g. :iso/budget-exhausted). LOUD, never green.
     :divergent    — required, and the oracle CONFIRMED a fault: a sampled
                     behaviour divergence or a broken call graph (:iso-broken).

   `gate-ok?` is true only for :verified and :not-required; the block-vs-warn
   policy on the verdict is the caller's."
  [action verify-result]
  (if-not (requires-behavior-preserved? action)
    {:verdict :not-required :required? false
     :detail "verb does not require behaviour preservation"}
    (classify-required verify-result)))

(def ActionArg
  "The Action whose law set decides whether preservation is required. Any map
   (or nil) is accepted; the generator draws verbs that require it and one
   that does not."
  [:maybe {:gen/elements [{:adt/type :Action :adt/variant :action/rename-symbol :qn "a/f" :new-name "g"}
                          {:adt/type :Action :adt/variant :action/move-form :qn "a/f" :to-file "/b.clj"}
                          {:adt/type :Action :adt/variant :action/make-pure :qn "a/f"}
                          nil]}
   :map])

(m/=> classify [:=> [:cat ActionArg VerifyResult] BehaviorVerdict])

(defn gate-ok?
  "Should a commit/merge advance on this `verdict`? Only when behaviour is
   preserved (:verified) or preservation is not required (:not-required).
   :abstain and :divergent both fail the gate."
  [verdict]
  (contains? #{:verified :not-required} (:verdict verdict)))

(m/=> gate-ok? [:=> [:cat [:maybe :map]] :boolean])
