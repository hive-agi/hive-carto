;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.edge-policy-test
  "Trifecta for the scan edge-write policy — the retry-then-fail-loud +
   NEVER-RECONCILE-ON-AN-INCOMPLETE-WRITE invariant.

   The property + mutation facets are SYNTHESIZED from the malli schemas by
   hive-schemas.test — no hand-written generator, oracle, or mutant. The schema
   is the single source: tighten EdgeWriteOutcome/PolicyDecision and the tests
   tighten with it.

   Hand-written below only what a schema cannot state:
     - the classification table (which status a given count-triple maps to)
     - rule ORDER, which is a contract, not a shape
     - the NO-NUKE gate: an incomplete write must never sweep prior edges
     - the retry driver through scan-project-core* (injected transactor + sleep)

   Regression anchors (both destructive, both real):
     TOTAL   — a transient KG :carto write-bridge blip committed 0 of 15 edges;
               an ungated reconcile :full would then retract the PRIOR good
               scan's edges, taking the scope from fully-indexed to EMPTY.
     PARTIAL — write-edge-chunks! ISOLATES per-chunk errors, so a mid-scan blip
               commits some chunks and drops others. committed>0 alone therefore
               does NOT mean the write was complete; the dropped chunks' edges
               keep a :last-verified older than scan-start and the sweep would
               retract exactly them. :chunks-err is the completeness signal —
               :committed (DATOMS) and :collected (EDGES) are different units
               and must never be compared to detect this."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-schemas.test :as hst]
            [hive-test.mutation :as mut]
            [hive-carto.cartography.scan.edge-policy :as ep]
            [hive-carto.cartography.scan.loop :as sloop]
            [hive-carto.cartography.scan.result :as result]
            [hive-carto.cartography.scan.diagnostics :as diag]
            [hive-carto.cartography.reconcile :as reconcile]
            [hive-carto.cartography.scope :as cscope]
            [hive-carto.cartography.config :as carto-config]))

(def ^:private complete-statuses #{:ok :retried-ok :empty-collected})
(def ^:private failed-statuses   #{:failed-absent :failed})

(defn- outcome
  "committed (DATOMS), collected (EDGES), chunks-err, transactor-present?, attempts."
  [committed collected chunks-err present? attempts]
  (ep/classify {:committed committed :collected collected :chunks-err chunks-err
                :transactor-present? present? :attempts attempts}))

;; ============================================================================
;; Schema-synthesized — property + mutation, generated from the malli schemas
;; ============================================================================

;; THEOREM: classify is total over EdgeWriteResult, carries the counts through
;; untouched, and marks EVERY incomplete write untrustworthy — a total drop
;; (0 committed) AND a partial (chunks-err>0 despite committed>0). The
;; reconcile-iff-complete clause is the no-nuke theorem at the type level.
(hst/deftrifecta-from-schema classify-derives-status
  hive-carto.cartography.scan.edge-policy/classify
  {:in       ep/EdgeWriteResult
   :out      ep/EdgeWriteOutcome
   :rel      (fn [in out]
               (let [{:keys [committed collected chunks-err
                             transactor-present? attempts]} in
                     ks [:committed :collected :chunks-err
                         :transactor-present? :attempts]
                     st (:status out)]
                 (and
                  ;; counts pass through untouched — classify only adds :status
                  (= (select-keys in ks) (select-keys out ks))
                  (= st
                     (cond
                       (zero? collected)                        :empty-collected
                       (and (pos? committed) (pos? chunks-err)) :partial
                       (pos? committed)                         (if (> attempts 1)
                                                                  :retried-ok :ok)
                       (not transactor-present?)                :failed-absent
                       :else                                    :failed))
                  ;; THE GATE: reconcile is permitted iff the write was COMPLETE
                  (= (ep/reconcile-ok? out) (contains? complete-statuses st))
                  ;; a dropped chunk is never trustworthy, however much committed
                  (if (and (pos? committed) (pos? chunks-err))
                    (and (= :partial st)
                         (ep/dirty? out)
                         (not (ep/reconcile-ok? out))
                         (not (ep/failed? out)))   ; a partial must NOT hard-fail
                    true)
                  ;; a total drop is never trustworthy either
                  (if (and (zero? committed) (pos? collected))
                    (and (ep/failed? out) (not (ep/reconcile-ok? out)))
                    true))))
   :mutation true
   :num-tests 400})

;; THEOREM: decide is total over PolicyContext, and reconcile? is true ONLY for
;; a COMPLETE write — never for :partial, never for a failure, never mid-retry.
(hst/deftrifecta-from-schema decide-is-coherent
  hive-carto.cartography.scan.edge-policy/decide
  {:in       ep/PolicyContext
   :out      ep/PolicyDecision
   :rel      (fn [in out]
               (let [{:keys [status attempts max-attempts]} in
                     {:keys [retry? reconcile? fail? dirty?]} out
                     complete?   (contains? complete-statuses status)
                     failed?     (contains? failed-statuses status)
                     incomplete? (not complete?)]
                 (and
                  ;; THE INVARIANT: sweep iff complete. Nothing else may sweep.
                  (= reconcile? complete?)
                  ;; never both sweep and fail
                  (not (and reconcile? fail?))
                  ;; a retry is never terminal
                  (or (not retry?) (and (not fail?) (not reconcile?)))
                  ;; only an outright failure hard-fails; a partial never does
                  (or (not fail?) failed?)
                  (if incomplete?
                    (if (< attempts max-attempts)
                      (and retry? (not reconcile?) (not fail?))
                      ;; exhausted: dirty + no sweep; hard-fail only if failed
                      (and (not retry?) (not reconcile?) dirty?
                           (= fail? failed?)))
                    (and (not retry?) reconcile? (not fail?) (not dirty?))))))
   :mutation true
   :num-tests 400})

;; ============================================================================
;; Unit — the classification table (a schema cannot say WHICH status)
;; ============================================================================

(deftest classify-covers-every-status
  (testing "a clean first-pass write"
    (is (= :ok (:status (outcome 150 15 0 true 1)))))
  (testing "a write that only landed after a retry"
    (is (= :retried-ok (:status (outcome 150 15 0 true 2)))))
  (testing "nothing to write is not a failure"
    (is (= :empty-collected (:status (outcome 0 0 0 true 1))))
    (is (= :empty-collected (:status (outcome 0 0 0 false 1)))))
  (testing "PARTIAL: datoms landed, but a chunk was dropped"
    (is (= :partial (:status (outcome 100 15 1 true 1))))
    (is (= :partial (:status (outcome 100 15 1 true 3))))
    (testing "even a single failed chunk out of many taints the whole phase"
      (is (= :partial (:status (outcome 79000 8000 1 true 1))))))
  (testing "edges collected, none committed, bridge ABSENT — the transient"
    (is (= :failed-absent (:status (outcome 0 15 0 false 1)))))
  (testing "edges collected, none committed, bridge PRESENT — breaker/WAL/schema"
    (is (= :failed (:status (outcome 0 15 0 true 1))))
    (is (= :failed (:status (outcome 0 15 3 true 1)))
        "every chunk threw => total failure, not partial")))

(deftest committed-and-collected-are-different-units
  (testing "a COMPLETE write commits ~10 datoms per edge — this is NOT a partial"
    (let [o (outcome 150 15 0 true 1)]
      (is (= :ok (:status o)))
      (is (true? (ep/reconcile-ok? o))
          "committed(150 datoms) vs collected(15 edges) must never be compared")))
  (testing "chunks-err, not a count mismatch, is what marks a write incomplete"
    (is (= :partial (:status (outcome 150 15 1 true 1))))))

;; ============================================================================
;; NO-NUKE — the regressions this namespace exists for
;; ============================================================================

(deftest partial-write-retries-then-accepts-but-never-reconciles
  (testing "committed>0 and chunks-err>0 => retry while attempts remain"
    (let [o (outcome 100 15 1 true 1)]
      (is (= :partial (:status o)))
      (is (true? (:retry? (ep/decide {:status :partial :attempts 1 :max-attempts 3})))
          "a partial is retried like any other incomplete write")))

  (testing "retries exhausted => ACCEPT the partial, but SKIP the sweep + mark dirty"
    (let [o (outcome 100 15 1 true 3)
          d (ep/decide {:status :partial :attempts 3 :max-attempts 3})]
      (is (false? (:retry? d)))
      (is (false? (:fail? d))
          "a partial must NOT hard-fail — the committed edges stand")
      (is (true?  (:dirty? d)) "but the scope needs a rescan to complete")
      (is (false? (:reconcile? d))
          "NO-NUKE: the dropped chunks' edges would be retracted by the sweep")
      (is (false? (ep/reconcile-ok? o)))
      (is (true?  (ep/dirty? o)))
      (is (false? (ep/failed? o)) "not a failure")
      (is (nil?   (ep/failure-error o)) "so no hard error")
      (is (some?  (ep/partial-warning o)) "a warning instead")
      (is (re-find #"reconcile-sweep was SKIPPED" (ep/partial-warning o))))))

(deftest transient-absent-bridge-retries-then-fails-and-never-reconciles
  (testing "committed==0, collected>0, transactor-nil => retry while attempts remain"
    (is (true? (:retry? (ep/decide {:status :failed-absent :attempts 1 :max-attempts 3})))))

  (testing "retries exhausted => fail loud + dirty, and the sweep is SKIPPED"
    (let [o (outcome 0 15 0 false 3)
          d (ep/decide {:status :failed-absent :attempts 3 :max-attempts 3})]
      (is (false? (:retry? d)))
      (is (true?  (:fail? d))  "hard error, not a buried warning")
      (is (true?  (:dirty? d)))
      (is (false? (:reconcile? d)))
      (is (false? (ep/reconcile-ok? o)))
      (is (true?  (ep/failed? o)))
      (is (some?  (ep/failure-error o)))))

  (testing "a healthy write still reconciles — the gate must not be a blanket veto"
    (let [o (outcome 150 15 0 true 1)]
      (is (true?  (ep/reconcile-ok? o)))
      (is (false? (ep/failed? o)))
      (is (false? (ep/dirty? o)))
      (is (nil?   (ep/failure-error o)))
      (is (nil?   (ep/partial-warning o)))))

  (testing "an empty scope reconciles (nothing failed to write)"
    (is (true? (ep/reconcile-ok? (outcome 0 0 0 true 1))))))

(deftest reconcile-gate-actually-skips-the-sweep
  (let [run (fn [write-ok?]
              (let [swept (atom [])]
                (with-redefs [carto-config/reconcile-on-scan? (constantly true)
                              cscope/invalidate-on-scan!      (fn [& _] nil)
                              reconcile/sweep-full-scope!     (fn [pid _start]
                                                                (swap! swept conj pid)
                                                                {:retracted 99})]
                  (let [r (result/reconcile!
                           (cond-> {:mode :full :project-id "probe"
                                    :scan-start (java.util.Date.) :aborted? false}
                             (some? write-ok?) (assoc :write-ok? write-ok?)))]
                    {:retracted r :swept @swept}))))]

    (testing "write-ok? false => sweep-full-scope! is NEVER called"
      (let [{:keys [retracted swept]} (run false)]
        (is (= 0 retracted) "no edges retracted")
        (is (empty? swept)  "the destructive sweep never ran")))

    (testing "write-ok? true => sweep runs as before (no regression)"
      (let [{:keys [retracted swept]} (run true)]
        (is (= 99 retracted))
        (is (= ["probe"] swept))))

    (testing "omitting write-ok? preserves the pre-hardening default (sweeps)"
      (let [{:keys [retracted swept]} (run nil)]
        (is (= 99 retracted))
        (is (= ["probe"] swept))))))

;; Would the gate actually CATCH a broken reconcile-ok?? Each mutant is a
;; plausible way to reintroduce a nuke — including the exact partial-nuke hole.
(mut/deftest-mutations reconcile-gate-catches-mutants
  hive-carto.cartography.scan.edge-policy/reconcile-ok?
  [["always trusts the write — sweep after a dropped write"
    (fn [_outcome] true)]
   ["trusts any write that committed something — THE PARTIAL-NUKE HOLE"
    (fn [o] (pos? (long (or (:committed o) 0))))]
   ["guards only the outright failures, letting a partial through"
    (fn [o] (not (contains? #{:failed-absent :failed} (:status o))))]
   ["compares datoms to edges to guess completeness (wrong units)"
    (fn [o] (>= (long (or (:committed o) 0)) (long (or (:collected o) 0))))]]
  (fn []
    (is (false? (ep/reconcile-ok? (outcome 100 15 1 true 3)))
        "a PARTIAL write must never authorize the sweep, however much committed")
    (is (false? (ep/reconcile-ok? (outcome 0 15 0 false 3)))
        "an absent-bridge failure must never authorize the sweep")
    (is (false? (ep/reconcile-ok? (outcome 0 15 0 true 3)))
        "a present-but-zero failure must never authorize the sweep either")
    (is (true? (ep/reconcile-ok? (outcome 150 15 0 true 1)))
        "but a COMPLETE write must still sweep — the gate is not a blanket veto")))

;; ============================================================================
;; Unit — rule ORDER + OCP (contracts, not shapes)
;; ============================================================================

(deftest rule-order-is-the-contract
  (testing "RetryRule must precede the terminal rules"
    (let [reordered [(ep/->TrustworthyRule)
                     (ep/->PartialAcceptRule)   ;; deliberately mis-ordered
                     (ep/->FailRule)
                     (ep/->RetryRule)]
          ctx       {:status :partial :attempts 1 :max-attempts 3}]
      (is (true?  (:retry? (ep/decide ctx ep/default-rules)))
          "correct order retries the partial on attempt 1")
      (is (false? (:retry? (ep/decide ctx reordered)))
          "with PartialAccept first the retry is swallowed")
      (testing "but even mis-ordered the gate still refuses to sweep"
        (is (false? (:reconcile? (ep/decide ctx reordered))))))))

(deftest chain-is-open-for-extension
  (testing "a new rule composes without touching decide (OCP)"
    (let [never-reconcile (reify ep/IEdgeWritePolicyRule
                            (-decide [_ _ctx]
                              {:retry? false :reconcile? false :fail? false :dirty? false}))
          rules           (cons never-reconcile ep/default-rules)]
      (is (false? (:reconcile? (ep/decide {:status :ok :attempts 1 :max-attempts 3} rules)))
          "the prepended rule wins over the default TrustworthyRule"))))

(deftest predicates-agree-with-the-rule-chain-at-terminal
  (testing "reconcile-ok?/failed?/dirty? are exactly the terminal decision's switches"
    (doseq [[c col ce p a] [[150 15 0 true 1] [150 15 0 true 2] [0 0 0 true 1]
                            [100 15 1 true 3] [0 15 0 false 3] [0 15 0 true 3]]]
      (let [o (outcome c col ce p a)
            d (ep/decide {:status (:status o) :attempts a :max-attempts 3})]
        (is (= (ep/reconcile-ok? o) (:reconcile? d)))
        (is (= (ep/failed? o)       (:fail? d)))
        (is (= (ep/dirty? o)        (:dirty? d)))))))

;; ============================================================================
;; Diagnostics — the :transactor-absent sub-case
;; ============================================================================

(deftest diagnostics-names-the-transactor-absent-class
  (let [base {:forms 21 :edges 0 :collected-edges 15 :call-graph-input-size 12}]
    (testing "bridge absent => names the bridge, NOT breaker/WAL/schema"
      (let [w (diag/silent-edges-warning (assoc base :transactor-present? false))]
        (is (re-find #"write-bridge was ABSENT" w))
        (is (re-find #"NOT a breaker/WAL/schema fault" w))
        (is (re-find #"reconcile-sweep was SKIPPED" w))))
    (testing "bridge present => still the old breaker/WAL/schema advice"
      (let [w (diag/silent-edges-warning (assoc base :transactor-present? true))]
        (is (re-find #"circuit-breaker" w))
        (is (not (re-find #"ABSENT" w)))))
    (testing "unknown presence => back-compat :kg-write-zero"
      (is (re-find #"circuit-breaker" (diag/silent-edges-warning base))))
    (testing "an empty LSP call-graph is still its own sub-case"
      (is (re-find #"LSP call-graph was empty"
                   (diag/silent-edges-warning
                    (assoc base :call-graph-input-size 0 :transactor-present? false)))))
    (testing "no silent-edges warning when edges landed (a partial has its own)"
      (is (nil? (diag/silent-edges-warning (assoc base :edges 100)))))))

;; ============================================================================
;; Contract — the retry driver through scan-project-core* (injected ports)
;; ============================================================================

(defn- drive-edge-phase
  "Run scan-project-core*'s edge phase against an injected bridge.
     :absent-passes  N | :forever | 0   — write passes with the bridge down
     :err-chunks     N                  — chunks-err reported per non-empty write
                                          (simulates write-edge-chunks! isolating
                                          a failed chunk while others commit)
   All IO injected — no LSP/GPU/KG.

   The batch entry is keyed by the STRING qn \"a\", the key the embed answers
   for it: a keyword key would read as an unlanded snippet upsert and mark the
   scope needs-rescan for a reason unrelated to the edge write."
  [{:keys [absent-passes err-chunks max-attempts]
    :or   {absent-passes 0 err-chunks 0 max-attempts 3}}]
  (let [passes (atom 0)
        slept  (atom [])
        up?    (fn [] (if (= absent-passes :forever)
                        false
                        (> @passes absent-passes)))
        pull   (let [done (atom false)]
                 (fn [] (when-not @done (reset! done true) {:entries {"a" 1} :errors []})))
        r (sloop/scan-project-core*
           {:pull-batch-fn pull
            :embed-fn      (fn [es] (into {} (map (fn [[k _]] [(name k) (str "id-" (name k))])) es))
            :mem-check-fn  (constantly {:level :ok :snapshot {} :heap-pct 10})
            ;; 15 call edges — mirrors the carto-probe scope exactly
            :collect-call-fn  (fn [_] (vec (repeat 15 {:from "a" :to "b" :relation :depends-on})))
            :collect-proto-fn (fn [_] [])
            :collect-mxo-fn   (fn [_] [])
            :write-edges-fn   (fn [edge-seq]
                                (let [n (count edge-seq)]
                                  (if (zero? n)
                                    {:committed 0 :requested 0 :chunks-err 0}
                                    (do (swap! passes inc)
                                        (if (up?)
                                          ;; 10 datoms/edge; err-chunks dropped
                                          {:committed  (* 10 n)
                                           :requested  n
                                           :chunks-err err-chunks}
                                          {:committed 0 :requested n :chunks-err 0})))))
            :transactor-present-fn up?
            :sleep-fn      (fn [ms] (swap! slept conj ms))
            :max-attempts  max-attempts
            :backoff-ms    250
            :n-batches     1})]
    {:core-r r :outcome (:edge-write-outcome r) :backoffs @slept}))

(deftest partial-write-through-the-core-skips-reconcile
  (testing "a chunk fails on every attempt => :partial, edges kept, sweep BLOCKED"
    (let [{:keys [core-r outcome backoffs]} (drive-edge-phase {:err-chunks 1})]
      (is (= :partial (:status outcome)))
      (is (= 3 (:attempts outcome)) "retried to the bound, then accepted")
      (is (= [250 500] backoffs))
      (is (pos? (:edge-count core-r)) "the committed edges are KEPT")
      (is (= 1 (:chunks-err core-r)) "the completeness signal reached the core")
      (is (false? (ep/reconcile-ok? outcome)) "NO-NUKE: the sweep must be skipped")
      (is (true?  (ep/dirty? outcome)))
      (is (false? (ep/failed? outcome)) "but the scan is not a hard failure")
      (testing "and it surfaces as a WARNING + :needs-rescan, not an error"
        (let [d (result/assemble-diagnostics
                 {:kind :scan :files 1 :forms 1 :edges (:edge-count core-r)
                  :collected-edges 15 :call-graph-input-size 12
                  :core-r core-r :split-cljel? false})
              r (result/assemble core-r d 0)]
          (is (empty? (:errors d)) "a partial does not error the scan")
          (is (some #(re-find #"edge write PARTIAL" %) (:warnings d)))
          (is (true? (:needs-rescan r))))))))

(deftest partial-that-heals-on-retry-reconciles
  (testing "if a later attempt writes every chunk cleanly, the write IS complete"
    (let [{:keys [outcome]} (drive-edge-phase {:err-chunks 0 :absent-passes 1})]
      (is (= :retried-ok (:status outcome)))
      (is (true?  (ep/reconcile-ok? outcome)) "a healed write may sweep")
      (is (false? (ep/dirty? outcome))))))

(deftest retry-recovers-when-the-bridge-comes-back
  (let [{:keys [core-r outcome backoffs]} (drive-edge-phase {:absent-passes 1})]
    (is (= :retried-ok (:status outcome)))
    (is (pos? (:edge-count core-r)))
    (is (pos? (count backoffs)))
    (is (true? (ep/reconcile-ok? outcome)))))

(deftest permanent-absence-fails-loud-and-blocks-the-sweep
  (let [{:keys [core-r outcome backoffs]} (drive-edge-phase {:absent-passes :forever})]
    (is (= :failed-absent (:status outcome)))
    (is (= 3 (:attempts outcome)) "bounded — exactly max-attempts, no spin")
    (is (= [250 500] backoffs))
    (is (= 0 (:edge-count core-r)))
    (is (= 15 (:collected-edges core-r)))
    (is (false? (ep/reconcile-ok? outcome)))
    (is (true?  (ep/failed? outcome)))
    (testing "and the failure surfaces as a hard ERROR"
      (let [d (result/assemble-diagnostics
               {:kind :scan :files 1 :forms 1 :edges 0 :collected-edges 15
                :call-graph-input-size 12 :core-r core-r :split-cljel? false})]
        (is (some #(re-find #"edge write FAILED" %) (:errors d)))
        (is (some #(re-find #"needs rescan" %) (:errors d)))))))

(deftest healthy-scan-is-unaffected-by-the-hardening
  (testing "bridge up, no failed chunks — one pass, no retry, no backoff, sweeps"
    (let [{:keys [core-r outcome backoffs]} (drive-edge-phase {})]
      (is (= :ok (:status outcome)) "not :retried-ok — it never retried")
      (is (= 1 (:attempts outcome)))
      (is (= 0 (:chunks-err core-r)))
      (is (empty? backoffs) "a healthy scan never sleeps")
      (is (true?  (ep/reconcile-ok? outcome)))
      (is (false? (ep/dirty? outcome)))
      (testing "and produces no errors/warnings, and does not ask for a rescan"
        (let [d (result/assemble-diagnostics
                 {:kind :scan :files 1 :forms 1 :edges (:edge-count core-r)
                  :collected-edges 15 :call-graph-input-size 12
                  :core-r core-r :split-cljel? false})
              r (result/assemble core-r d 7)]
          (is (empty? (:errors d)))
          (is (empty? (:warnings d)))
          (is (false? (:needs-rescan r)))
          (is (= 7 (:reconciled r))))))))

(deftest max-attempts-1-preserves-single-pass-callers
  (testing "callers that inject no retry deps behave exactly as before"
    (let [{:keys [outcome backoffs]} (drive-edge-phase {:absent-passes :forever
                                                        :max-attempts 1})]
      (is (= 1 (:attempts outcome)))
      (is (empty? backoffs))
      (is (= :failed-absent (:status outcome))))))
