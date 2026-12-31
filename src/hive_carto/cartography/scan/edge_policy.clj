;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.edge-policy
  "Pure policy for the scan edge-write phase — the bottom (types + decision)
   layer that hardens a transient KG :carto write-bridge blip against silent
   half-indexing and destructive reconcile-sweeps.

   Vocabulary (DDD):
     EdgeWriteResult  — raw counts for one write attempt + transactor presence.
     EdgeWriteOutcome — the classified value object (adds :status).
     EdgeWriteStatus  — #{:ok :retried-ok :empty-collected :failed-absent :failed}.
     PolicyDecision   — {:retry? :reconcile? :fail? :dirty?} for one outcome.

   The schemas are the single source: they drive the m/=> contracts AND the
   hive-schemas.test property/mutation facets. The retry/gate policy is an
   ordered rule-chain (OCP) — a new case is a new record, no edit to `decide`.

   Rationale (WHY): an earlier design decision, note 20260713162831-7d020249,
   no-nuke an earlier design decision. Not restated here."
  (:require [malli.core :as m]))

;; =============================================================================
;; Value Objects
;; =============================================================================

(def EdgeWriteStatus
  [:enum :ok :retried-ok :empty-collected :partial :failed-absent :failed])

(def nothing-collected-is-inert
  "Nothing collected => nothing written and nothing failed. Makes the impossible
   state (:collected 0 with :committed/:chunks-err positive) unrepresentable, so
   `classify`'s (zero? collected) short-circuit is total rather than lossy."
  [:fn {:error/message "collected=0 requires committed=0 and chunks-err=0"}
   (fn [{:keys [collected committed chunks-err]}]
     (or (pos? collected)
         (and (zero? committed) (zero? chunks-err))))])

(def EdgeWriteResult
  "Raw per-attempt counts + transactor presence — the `classify` input.

   `:committed` is a DATOM count; `:collected` an EDGE count. Different units:
   never compare them to detect an incomplete write. `:chunks-err` (from
   edge-writer/write-edge-chunks!) is the ONLY completeness signal."
  [:and
   [:map {:closed true}
    [:committed           [:int {:min 0}]]
    [:collected           [:int {:min 0}]]
    [:chunks-err          [:int {:min 0}]]
    [:transactor-present? :boolean]
    [:attempts            [:int {:min 1}]]]
   nothing-collected-is-inert])

(def EdgeWriteOutcome
  "An EdgeWriteResult with its terminal :status — the VO the reconcile-gate,
   diagnostics and dirty-flag all dispatch off."
  [:and
   [:map {:closed true}
    [:committed           [:int {:min 0}]]
    [:collected           [:int {:min 0}]]
    [:chunks-err          [:int {:min 0}]]
    [:transactor-present? :boolean]
    [:attempts            [:int {:min 1}]]
    [:status              EdgeWriteStatus]]
   nothing-collected-is-inert])

(def PolicyContext
  "Input to `decide`: the classified status + attempt bookkeeping."
  [:map {:closed true}
   [:status       EdgeWriteStatus]
   [:attempts     [:int {:min 1}]]
   [:max-attempts [:int {:min 1}]]])

(def PolicyDecision
  "The four independent policy switches for one edge-write outcome."
  [:map {:closed true}
   [:retry?     :boolean]
   [:reconcile? :boolean]
   [:fail?      :boolean]
   [:dirty?     :boolean]])

(def schemas
  "Declarative {schema-key malli-form} bundle for the shared registry."
  {:carto.scan.edge-policy/status   EdgeWriteStatus
   :carto.scan.edge-policy/result   EdgeWriteResult
   :carto.scan.edge-policy/outcome  EdgeWriteOutcome
   :carto.scan.edge-policy/context  PolicyContext
   :carto.scan.edge-policy/decision PolicyDecision})

(def ^:private failed-statuses #{:failed-absent :failed})

;; =============================================================================
;; Retry bounds
;; =============================================================================

(def default-max-attempts
  "Edge-write attempts before fail-loud (>=1; 1 disables retry)."
  3)

(def default-backoff-ms
  "Base linear backoff between edge-write attempts — attempt k sleeps k*base.
   Bounds a permanently-failing edge phase at ~750ms of added latency."
  250)

;; =============================================================================
;; Classification — one attempt's counts -> an EdgeWriteOutcome
;; =============================================================================

(defn classify
  "Derive the terminal EdgeWriteStatus for one edge-write attempt and return the
   EdgeWriteOutcome (the input result with :status assoced).

     collected==0                                  -> :empty-collected
     committed>0, chunks-err>0                     -> :partial  (INCOMPLETE)
     committed>0, attempts==1                      -> :ok
     committed>0, attempts>1                       -> :retried-ok
     committed==0, collected>0, transactor absent  -> :failed-absent
     committed==0, collected>0, transactor present -> :failed

   `:chunks-err` is the completeness signal — `:committed` (datoms) and
   `:collected` (edges) are different units and must never be compared."
  [{:keys [committed collected chunks-err transactor-present? attempts]
    :or   {chunks-err 0}
    :as   result}]
  (assoc result :status
         (cond
           (zero? collected)                     :empty-collected
           (and (pos? committed) (pos? chunks-err)) :partial
           (pos? committed)                      (if (> attempts 1) :retried-ok :ok)
           (not transactor-present?)             :failed-absent
           :else                                 :failed)))

;; =============================================================================
;; Policy rule-chain — one record per rule (ISP), chained (OCP)
;; =============================================================================

(defprotocol IEdgeWritePolicyRule
  "One policy rule. Returns a PolicyDecision when it recognizes the context, or
   nil to defer to the next rule. Adding a rule means adding a record — neither
   an existing rule nor `decide` has to change."
  (-decide [this ctx]))

(defrecord TrustworthyRule []
  IEdgeWritePolicyRule
  (-decide [_ {:keys [status]}]
    (when (#{:ok :retried-ok :empty-collected} status)
      {:retry? false :reconcile? true :fail? false :dirty? false})))

(defrecord RetryRule []
  IEdgeWritePolicyRule
  (-decide [_ {:keys [status attempts max-attempts]}]
    (when (and (#{:failed-absent :failed :partial} status)
               (< attempts max-attempts))
      {:retry? true :reconcile? false :fail? false :dirty? false})))

(defrecord FailRule []
  IEdgeWritePolicyRule
  (-decide [_ {:keys [status]}]
    (when (failed-statuses status)
      {:retry? false :reconcile? false :fail? true :dirty? true})))

(defrecord PartialAcceptRule []
  IEdgeWritePolicyRule
  (-decide [_ {:keys [status]}]
    (when (= :partial status)
      {:retry? false :reconcile? false :fail? false :dirty? true})))

(def default-rules
  "Ordered, most-specific first. RetryRule MUST precede PartialAcceptRule and
   FailRule — else a still-retryable incomplete write settles prematurely.
   PartialAcceptRule and FailRule are the terminal backstops (they fire once
   attempts==max-attempts) and both encode the NO-NUKE gate (:reconcile? false);
   only FailRule hard-fails — a :partial KEEPS its committed edges, it just may
   not sweep."
  [(->TrustworthyRule) (->RetryRule) (->PartialAcceptRule) (->FailRule)])

(defn decide
  "Fold the rule chain against a PolicyContext -> PolicyDecision. Injectable
   chain (DIP): a caller may extend/reorder without touching this fn."
  ([ctx] (decide ctx default-rules))
  ([ctx rules]
   (or (some #(-decide % ctx) rules)
       {:retry? false :reconcile? true :fail? false :dirty? false})))

;; =============================================================================
;; Terminal predicates — what the scan variants consume off the outcome VO
;; =============================================================================

(defn reconcile-ok?
  "May the post-scan reconcile-sweep run for this outcome? True ONLY when the
   write was COMPLETE (:ok / :retried-ok / :empty-collected).

   False for :partial as well as the outright failures — the NO-NUKE gate. An
   incomplete write leaves edges whose :last-verified still predates scan-start,
   and `reconcile! :full` retracts exactly those. A nil outcome (pre-hardening
   callers) reconciles, preserving old behaviour."
  [outcome]
  (not (boolean (#{:failed-absent :failed :partial} (:status outcome)))))

(defn failed?
  "Did the edge write ultimately fail (transactor absent / 0 committed after
   retries)? Drives the hard error + dirty scope. Nil-safe."
  [outcome]
  (boolean (failed-statuses (:status outcome))))

(defn failure-error
  "Hard error string when `failed?`, else nil. Loud signal so finalize-scope!
   marks the scope :error (dirty / needs-rescan) rather than fully-indexed, and
   the reconcile-sweep is skipped."
  [{:keys [status committed collected attempts] :as outcome}]
  (when (failed? outcome)
    (format (str "Cartography edge write FAILED: %s — %d of %d edges committed "
                 "after %d attempt(s). Scope marked NOT fully-indexed (needs "
                 "rescan); reconcile-sweep SKIPPED to protect prior edges.")
            (if (= status :failed-absent)
              "KG :carto write-bridge absent (transactor nil) mid-edge-phase"
              "KG write committed 0 datoms with a present transactor (breaker/WAL/schema)")
            (long (or committed 0)) (long (or collected 0)) (long (or attempts 0)))))

;; =============================================================================
;; Contracts (malli)
;; =============================================================================

(m/=> classify [:=> [:cat EdgeWriteResult] EdgeWriteOutcome])

(m/=> decide
      [:function
       [:=> [:cat PolicyContext] PolicyDecision]
       [:=> [:cat PolicyContext [:sequential :any]] PolicyDecision]])

(m/=> reconcile-ok? [:=> [:cat [:maybe EdgeWriteOutcome]] :boolean])

(m/=> failed? [:=> [:cat [:maybe EdgeWriteOutcome]] :boolean])

(m/=> failure-error [:=> [:cat [:maybe EdgeWriteOutcome]] [:maybe :string]])

(defn dirty?
  "Must the scope be marked needs-rescan? True for any INCOMPLETE write —
   :partial (edges landed, but some chunks never reached the store) as well as
   the outright failures. Nil-safe."
  [outcome]
  (boolean (#{:failed-absent :failed :partial} (:status outcome))))

(defn partial-warning
  "Warning string when the edge write was PARTIAL (some chunks committed, some
   failed), else nil.

   A partial is NOT a hard error — the committed edges stand and the scan keeps
   them. But the write is INCOMPLETE: the edges in the failed chunks still carry
   a :last-verified older than scan-start, so the reconcile sweep would retract
   them. Hence sweep skipped + scope marked for rescan."
  [{:keys [status committed collected chunks-err attempts]}]
  (when (= :partial status)
    (format (str "Cartography edge write PARTIAL: %d chunk(s) failed after %d "
                 "attempt(s) — %d datoms committed for %d collected edges. The "
                 "edges in the failed chunks never reached the store, so the "
                 "reconcile-sweep was SKIPPED (it would have retracted them) "
                 "and the scope is marked for rescan.")
            (long (or chunks-err 0)) (long (or attempts 0))
            (long (or committed 0)) (long (or collected 0)))))

(m/=> dirty? [:=> [:cat [:maybe EdgeWriteOutcome]] :boolean])

(m/=> partial-warning [:=> [:cat [:maybe EdgeWriteOutcome]] [:maybe :string]])
