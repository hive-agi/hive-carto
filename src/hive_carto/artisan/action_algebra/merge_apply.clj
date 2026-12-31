;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.merge-apply
  "Action Algebra — the EFFECTFUL half of the merge gate (CARTO-RBT-A2).

   `merge/plan-merge` (A0) produces a candidate merged patch; `merge-gate/
   gate-decision` (A2-pure) folds a behaviour verdict into a final decision.
   This namespace is the bridge: it DRY-RUNS the merged patch to produce that
   verdict and then ALWAYS restores the pre-merge state — disk bytes AND the
   live var image — so the gate observes real post-merge behaviour without ever
   advancing a ref or leaving a trace. Advancing the merged ref is a later step
   (A1/A3).

   A merge of refactors must preserve behaviour (there is no per-verb exemption
   the way make-pure has at the commit level), so the dry-run classifies via
   `verify/classify-required`.

   Rationale — why the dry-run reloads twice (post-observe, then restore): hive
   memory note on behavior-iso pre-snapshotted reload."
  (:require [hive-dsl.result :as r]
            [hive-carto.artisan.action-algebra.commit :as commit]
            [hive-carto.artisan.action-algebra.merge-gate :as gate]
            [hive-carto.artisan.action-algebra.verify :as av]
            [hive-carto.carto-editing.behavior-iso :as biso]
            [hive-carto.carto-editing.patch-apply :as papply]
            [hive-carto.artisan.action-algebra.log :as alog]
            [hive-carto.artisan.action-algebra.store :as store]
            [hive-carto.artisan.carto.read :as cq]
            [hive-carto.carto-editing.reprojection :as reprojection]
            [malli.core :as m]
            [hive-carto.artisan.carto.algebra.schema :as ps]))

(defn merge-anchor-qns
  "Behaviour anchors for a `merged-patch`: every qn the patch writes plus their
   resolved callers (ctx `:callers` — qn -> #{caller-qn}). The set whose
   observable behaviour the merge must preserve."
  [merged-patch ctx]
  (let [qns     (commit/touched-qns merged-patch)
        callers (mapcat #(get-in ctx [:callers %] #{}) qns)]
    (vec (distinct (concat qns callers)))))

(defn- kg-callers
  "Global caller qns of `qn` from the carto KG (carto-callers); #{} on miss/throw."
  [qn scope]
  (into #{} (keep :qn) (r/rescue [] (cq/carto-callers {:qn qn :scope scope}))))

(defn- qn-in-kg?
  "True iff `qn` resolves to a carto-definition row — the carto KG knows it. Lets
   the anchor resolver tell a genuine zero-caller qn from one the KG never indexed."
  [qn scope]
  (boolean (first (r/rescue [] (cq/carto-definition {:qn qn :scope scope})))))

(defn anchor-resolution
  "Resolve the behaviour-anchor set for `merged-patch`. With a ctx `:scope`, global
   callers are read from the carto KG (carto-callers): the anchor set is the touched
   qns ∪ their global callers ∪ any ctx `:callers`. Returns
   {:anchor-qns [...] :resolved? bool :unresolved [...]}.

   `resolved?` is false ONLY when a :scope is present AND some touched qn is absent
   from the carto KG (carto-definition miss): its callers cannot be enumerated, so
   the anchor set is incomplete and the gate must ABSTAIN rather than verify a partial
   set — a KG miss must not read as 'no callers' (the silent-zero guard). With no
   :scope, falls back to ctx `:callers` and `resolved?` is true (legacy, no KG claim)."
  [merged-patch ctx]
  (let [scope (:scope ctx)
        base  (merge-anchor-qns merged-patch ctx)]
    (if-not scope
      {:anchor-qns base :resolved? true :unresolved []}
      (let [touched    (commit/touched-qns merged-patch)
            unresolved (vec (remove #(qn-in-kg? % scope) touched))
            kg-cs      (mapcat #(kg-callers % scope) touched)]
        {:anchor-qns (vec (distinct (concat base kg-cs)))
         :resolved?  (empty? unresolved)
         :unresolved unresolved}))))

(defn verify-merge!
  "Dry-run `merged-patch` to produce a B0 behaviour verdict, then ALWAYS restore
   the pre-merge state. Never advances a ref, never leaves a trace.

   First resolves the behaviour-anchor set via `anchor-resolution`. When a ctx
   :scope is present and a touched qn is absent from the carto KG, the anchor set
   is incomplete — verify-merge! ABSTAINs ({:verdict :abstain :behavior
   :anchors-unresolved}) WITHOUT a dry-run rather than verify a partial set.

   Otherwise: snapshot pre-bindings -> snapshot file bytes -> apply the patch to
   disk (plain write, no internal verify) -> reload changed nses (so the oracle
   reads POST behaviour) -> verify-iso-and-behavior -> roll back bytes -> reload
   changed nses again (restore the PRE image) -> classify (always-required).
   The byte rollback is conditional on the apply's post-images, so an edit
   another agent landed during the dry run is not erased.

   Returns the `av/classify-required` verdict map, an `:anchors-unresolved`
   abstain, or the apply r/err when the merged patch could not be applied."
  [merged-patch ctx]
  (let [{:keys [anchor-qns resolved? unresolved]} (anchor-resolution merged-patch ctx)]
    (if-not resolved?
      {:verdict    :abstain
       :behavior   :anchors-unresolved
       :unresolved unresolved
       :detail     "touched qns absent from the carto KG — caller set unreliable, held for review"}
      (let [files     (commit/touched-files merged-patch ctx)
            pre-binds (biso/snapshot-bindings anchor-qns)
            snapshot  (papply/snapshot-files! files)
            applied   (papply/apply-patch! merged-patch {})]
        (if (r/err? applied)
          (do (papply/rollback! snapshot)
              (biso/reload-changed-namespaces! files)
              applied)
          (let [_    (biso/reload-changed-namespaces! files)
                bres (r/rescue nil
                       (biso/verify-iso-and-behavior
                        {:anchor-qns    (set anchor-qns)
                         :samples-by-qn (:samples-by-qn ctx {})
                         :pre-bindings  pre-binds
                         :changed-files files
                         :scope         (:scope ctx)
                         :auto-gen?     (get ctx :auto-gen? true)}))]
            (papply/rollback! snapshot (papply/post-images applied))
            (biso/reload-changed-namespaces! files)
            (av/classify-required bres)))))))

(defn gate-merge!
  "Top-level merge gate over an A0 `merge-result` (`merge/plan-merge` output).
   When the merge is structurally `:auto`, dry-run its merged patch through
   `verify-merge!` and fold the verdict into the pure `gate/gate-decision`.
   Non-:auto results (conflict / disjoint-roots / unknown-tip) carry no merged
   patch, so they pass straight through with a nil verdict.

   An apply failure on an :auto merge (the preview no longer applies on current
   disk) is held for review with an :apply-failed abstain — honest, never
   auto-advanced. Read-only w.r.t. durable state: the dry-run rolls back."
  [merge-result ctx]
  (if (not= :auto (:status merge-result))
    (gate/gate-decision merge-result nil)
    (let [verdict (verify-merge! (:merged-patch merge-result) ctx)]
      (if (r/err? verdict)
        {:decision     :review
         :base         (:base merge-result)
         :verification {:verdict :abstain :behavior :apply-failed
                        :error   (:error verdict)
                        :detail  "merged patch did not apply on current disk — held for review"}}
        (gate/gate-decision merge-result verdict)))))

(defn merge!
  "Effectful merge: gate an A0 `merge-result` (`merge/plan-merge` output) through
   `gate-merge!`, and on a :ready decision mint a two-parent merge commit and
   advance `target-ref`. First-parent-linear (CARTO-RBT-A3): the commit `target-ref`
   currently points at becomes the first parent (`:parent-id`); the OTHER merge tip
   becomes the second parent (`:merge-parent-id`, provenance). The merged patch is
   re-applied for real and its pre-edit byte snapshot and post-image hashes are
   stored for undo; the behaviour
   oracle is NOT re-run — the gate verdict is reused (and persisted on the commit as
   :commit/verification, CARTO-RBT-B0b). On success the carto KG is re-projected
   over the touched files; the owed re-projection is marked on the commit
   (:commit/reproject-scope) and cleared once done (CARTO-RBT-A4).

   `target-ref` must point at one of `merge-result`'s `:a-tip`/`:b-tip`.

   Returns the gate decision, augmented on success:
     {:decision :merged :commit c :commit-id id :ref target-ref
      :merged-patch p :base id :verification v}
   Non-:ready decisions pass through untouched (no ref advances). A ref that
   points at neither tip, or a merged patch that no longer applies, is held with
   an :abstain — no ref advances."
  [merge-result ctx target-ref]
  (let [decision (gate-merge! merge-result ctx)]
    (if-not (gate/ready? decision)
      decision
      (let [target-tip (store/ref-commit-id target-ref)
            {:keys [a-tip b-tip merged-patch base]} merge-result
            source-tip (cond (= target-tip a-tip) b-tip
                             (= target-tip b-tip) a-tip
                             :else ::not-a-tip)]
        (if (= source-tip ::not-a-tip)
          {:decision     :review
           :base         base
           :verification {:verdict :abstain :behavior :stale-ref
                          :detail (str "target-ref '" target-ref "' points at " target-tip
                                       ", not a merge tip (" a-tip " / " b-tip ") — held, no advance")}}
          (let [files    (commit/touched-files merged-patch ctx)
                snapshot (papply/snapshot-files! files)
                applied  (papply/apply-patch! merged-patch {})]
            (if (r/err? applied)
              {:decision     :review
               :base         base
               :verification {:verdict :abstain :behavior :apply-failed
                              :error   applied
                              :detail  "verified in dry-run but failed to re-apply for the real merge — held, no advance"}}
              (let [owes?  (boolean (and (:scope ctx) (seq files)))
                    commit (alog/make-commit
                            {:id              (str (java.util.UUID/randomUUID))
                             :parent-id       target-tip
                             :merge-parent-id source-tip
                             :timestamp       (java.util.Date.)
                             :patch           merged-patch
                             :snapshot        snapshot
                             :post-images     (papply/post-images applied)
                             :verification    (:verification decision)
                             :reproject-scope (when owes? (:scope ctx))})]
                (biso/reload-changed-namespaces! files)
                (if (store/skipped? (store/append-commit! commit))
                  ;; Above the hard cap no merge commit was stored: the ref
                  ;; must not point at it.
                  {:decision     :review
                   :base         base
                   :verification {:verdict :abstain :behavior :skipped-hard-cap
                                  :detail  "action-log above its hard cap: the merge commit was not stored, no ref advances"}}
                  (do (store/set-ref! target-ref (:commit/id commit))
                      (when (and owes? (reprojection/succeeded? (commit/refresh-carto-kg! files (:scope ctx))))
                        (store/clear-reproject-scope! (:commit/id commit)))
                      (assoc decision
                             :decision  :merged
                             :commit    commit
                             :commit-id (:commit/id commit)
                             :ref       target-ref)))))))))))

(def ^:private AnchorCtx
  "The ctx keys the anchor resolvers read. `:scope` is a READ of the carto
   KG (rescued: a miss is an unresolved anchor, never a throw)."
  [:map
   [:callers {:optional true} [:map-of :string [:set :string]]]
   [:scope {:optional true} [:maybe [:string {:gen/elements ["covg-no-such-scope"]}]]]])

(m/=> merge-anchor-qns [:=> [:cat ps/Patch AnchorCtx] [:vector :string]])
(m/=> anchor-resolution [:=> [:cat ps/Patch AnchorCtx]
                         [:map [:anchor-qns [:vector :string]] [:resolved? :boolean]
                          [:unresolved [:vector :string]]]])