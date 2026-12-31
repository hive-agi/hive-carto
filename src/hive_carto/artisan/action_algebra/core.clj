;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.core
  "Action Algebra — the `plan` pipeline: the closed loop the north-star
   describes (mem `20260520202011-4178524b`).

       Action (intent-as-data)
         │  1. GUARDRAIL   law/check ctx  ── blocking? ──▶ r/err :law-violation
         ▼
       2. COMPILE          action → CartoPatch  (lower intent → syntax)
         │
         ▼
       3. GENERATE         conformal delta  (how the MAP must change to
         │                 stay conformal with the new TERRITORY)
         ▼
       r/ok Verdict {:patch :consequence :conformal-delta}   ── BEFORE commit

   The output is a VALUE: inspectable, replayable, storable. Nothing here
   touches the filesystem or the KG — `plan` produces the plan + its
   predicted consequence so a caller can decide before applying. Applying
   the patch and writing the predicted edges is a separate `commit!` verb
   (future), keeping `consequence-as-data BEFORE commit` honest.

   Stratification: this ns is the orchestration calculation. Every effect
   (carto reads that populate `ctx`, patch application) lives outside it.
   `plan` is pure given `ctx`, so a literal-map `ctx` exercises the whole
   loop in a unit test."
  (:require [hive-dsl.result :as r]
            [hive-carto.artisan.action-algebra.action :as action]
            [hive-carto.artisan.action-algebra.ctx-schema :as ctxs]
            [hive-carto.artisan.action-algebra.law :as law]
            [hive-carto.artisan.action-algebra.invert :as invert]
            [hive-carto.artisan.carto.kernel.patch :as patch]
            [hive-carto.artisan.carto.algebra :as palg]
            [hive-carto.artisan.action-algebra.contract :as contract]
            [hive-carto.artisan.carto.kernel.target :as target]
            [hive-carto.artisan.carto.algebra.schema :as ps]
            [malli.core :as m]))

;; =============================================================================
;; 2. COMPILE — lower a semantic Action to a syntactic CartoPatch
;; =============================================================================

;; Lowering most verbs needs the rewritten form text, which an LLM (or a
;; recipe) supplies via ctx. When the bodies are present we build a real
;; patch; when absent we return r/err :needs-source — honestly, the same
;; way patch-algebra/invert-syntactic surfaces :needs-old-state rather than
;; faking it.

(defn- move-target-need
  [target]
  (case (:status target)
    :missing   :existing-target-file
    :invalid   :target-namespace
    :same-file :distinct-target-file
    :move-target))

(defn- require-op
  "Lower one already-resolved exact libspec. Alias/refer data is part of the
   moved form's executable contract; never widen it to a bare require."
  [file {:keys [ns as refer]}]
  (patch/carto-patch :patch/add-require
                     (cond-> {:file file :ns ns}
                       as          (assoc :as as)
                       (seq refer) (assoc :refer refer))))

(defn- compile-move-form
  "Pure move lowering. Resolve-context owns filesystem facts; this domain
   calculation only accepts a verified existing target plus exact libspec
   transfer facts. A missing destination is refused because the generic
   create-file op cannot prove it will not clobber a concurrent file."
  [action ctx]
  (let [qn           (action/primary-qn action)
        source       (get-in ctx [:source qn])
        proposed     (get-in ctx [:proposed qn])
        target       (:move/target ctx)
        requirements (:move/requirements ctx)
        schemas      (get-in ctx [:schemas qn])]
    (cond
      (not (string? source))
      (r/err :needs-source {:qn qn :need :source-body})

      (not (string? proposed))
      (r/err :needs-source {:qn qn :need :proposed-move-body})

      (not= source proposed)
      (r/err :invalid-action {:qn qn :need :move-body-unchanged
                              :source source :proposed proposed})

      (nil? target)
      (r/err :needs-target {:qn qn :need :move-target})

      (not= :existing (:status target))
      (r/err :needs-target {:qn qn :need (move-target-need target)
                            :target target})

      (not (string? (:ns target)))
      (r/err :needs-target {:qn qn :need :target-namespace :target target})

      (nil? requirements)
      (r/err :needs-source {:qn qn :need :move-requirements})

      (not= :resolved (:status requirements))
      (r/err :needs-source {:qn qn :need :source-require-specs
                             :requirements requirements})

      (seq (:conflicts requirements))
      (r/err :require-conflict {:qn qn :need :target-require-compatibility
                                :target target
                                :conflicts (:conflicts requirements)})

      :else
      (let [to-file      (:file target)
            require-ops  (mapv #(require-op to-file %) (:add-specs requirements))
            satellite-ops (mapv #(patch/carto-patch :patch/insert-form
                                                      {:file to-file
                                                       :body (:text %)
                                                       :after nil})
                                schemas)]
        (r/ok (palg/canonicalize
               (apply patch/concat-patch
                      (concat require-ops
                              [(patch/carto-patch :patch/insert-form
                                                  {:file to-file :body source :after nil})]
                              satellite-ops
                              [(patch/carto-patch :patch/delete-form
                                                  {:qn qn
                                                   :with-schemas? (boolean (seq schemas))})]))))))))

(defn- move-details
  "Reviewable consequence-as-data for a move. This is intentionally separate
   from lowering: callers can see incomplete territory facts before commit."
  [action ctx]
  (when (= :action/move-form (:adt/variant action))
    (let [qn (action/primary-qn action)]
      {:target       (:move/target ctx)
       :source       {:qn           qn
                      :body         (get-in ctx [:source qn])
                      :requirements (get-in ctx [:move/requirements :source-specs] [])
                      :required-nses (get-in ctx [:requires qn] #{})}
       :proposed     {:body (get-in ctx [:proposed qn])}
       :effects      {:values    (get-in ctx [:effect-set qn])
                      :resolved? (contains? (:effect-set ctx) qn)}
       :requirements (:move/requirements ctx)})))

(defn- contract-target-need
  [target]
  (case (:status target)
    :missing-file     :existing-owning-file
    :already-declared :absent-contract
    :unresolved       :resolved-contract-target
    :contract-target))

(defn- compile-install-contract
  "Pure contract-install lowering. Resolve-context owns the filesystem facts —
   the subject's owning file, the satellites already attached to it, and
   whether that file already requires malli.core. This domain calculation only
   accepts a resolved target and refuses anything it cannot see.

   Reads `ctx :contract/target`:
     {:status  :ready | :missing-file | :already-declared | :unresolved
      :file    owning file of the subject
      :require libspec to add, or nil when the file already satisfies it}"
  [action ctx]
  (let [qn      (action/primary-qn action)
        target  (:contract/target ctx)
        subject (invert/form-name qn)
        text    (contract/contract-text subject (:schema action) (:provenance action))]
    (cond
      (nil? target)
      (r/err :needs-target {:qn qn :need :contract-target})

      (not= :ready (:status target))
      (r/err :needs-target {:qn qn :need (contract-target-need target)
                            :target target})

      (not (string? (:file target)))
      (r/err :needs-target {:qn qn :need :contract-file :target target})

      (not (seq subject))
      (r/err :invalid-action {:qn qn :need :contract-subject})

      (nil? text)
      (r/err :invalid-action {:qn qn :need :function-schema
                              :schema (:schema action)})

      :else
      (let [file (:file target)]
        (r/ok (palg/canonicalize
               (apply patch/concat-patch
                      (concat
                       (when-let [req (:require target)]
                         [(require-op file req)])
                       [(patch/carto-patch :patch/insert-form
                                           {:file file
                                            :body text
                                            :after nil
                                            :target (target/qn-target qn)})]))))))))

(defn compile-action
  "Lower `action` to a canonicalised CartoPatch.

   Reads from `ctx`:
     :proposed  map qn -> new-body-string  (rewritten form text; for
                extract-effect, also boundary-ns -> boundary-form-string)
     :source    map qn -> old-body-string  (current form text, for moves)
     :file-of   map ns -> file-string      (extract-effect insert target)
     :lowered   map qn -> CartoPatch        (recipe/pre-built patch)
     :contract/target  resolved install-contract target (see
                `compile-install-contract`)

   Returns `(r/ok patch)` or `(r/err :needs-source {...})`."
  [action ctx]
  (let [qn       (action/primary-qn action)
        proposed (get-in ctx [:proposed qn])
        generated-patch (fn [recipe]
                          (if-let [p (get-in ctx [:lowered qn])]
                            (r/ok (palg/canonicalize p))
                            (if proposed
                              (r/ok (palg/canonicalize
                                     (patch/carto-patch :patch/replace-form
                                                        {:qn qn :new-body proposed})))
                              (r/err :needs-source {:qn qn
                                                    :need :generated-patch
                                                    :recipe recipe}))))]
    (case (:adt/variant action)
      ;; Hoist effects out: insert the form into the boundary file, then
      ;; replace the now-pure source form. Both bodies must be supplied;
      ;; the boundary file is resolved at the resolve-ctx boundary into
      ;; :file-of (falls back to the ns string when absent).
      :action/extract-effect-to-boundary
      (let [bns           (:boundary-ns action)
            boundary-form (get-in ctx [:proposed bns])
            boundary-file (get-in ctx [:file-of bns] bns)]
        (cond
          (not proposed)
          (r/err :needs-source {:qn qn :need :proposed-pure-body})

          (not boundary-form)
          (r/err :needs-source {:qn qn :need :boundary-body :boundary-ns bns})

          :else
          (r/ok (palg/canonicalize
                 (patch/concat-patch
                  (patch/carto-patch :patch/insert-form
                                     {:file boundary-file :body boundary-form :after nil})
                  (patch/carto-patch :patch/replace-form
                                     {:qn qn :new-body proposed}))))))

      :action/make-pure
      (if proposed
        (r/ok (palg/canonicalize
               (patch/carto-patch :patch/replace-form {:qn qn :new-body proposed})))
        (r/err :needs-source {:qn qn :need :proposed-pure-body}))

      ;; Move keeps its source body byte-identical, transfers only exact
      ;; source libspecs absent from the target, then co-moves schemas.
      ;; Target inspection/creation policy lives at resolve-ctx; this branch
      ;; is a pure fail-loud lowering over those facts.
      :action/move-form
      (compile-move-form action ctx)

      ;; Rename lowers via the carto rename composite, pre-built at the
      ;; resolve-ctx boundary and injected as :lowered (its KG read is an
      ;; effect that may not live in this pure ns). Absent → defer honestly.
      :action/rename-symbol
      (if-let [p (get-in ctx [:lowered qn])]
        (r/ok (palg/canonicalize p))
        (r/err :needs-source {:qn qn :need :caller-rewrites
                              :recipe :carto/rename-symbol}))

      ;; inline-form lowers via the carto inline composite, pre-built at the
      ;; resolve-ctx boundary and injected as :lowered (AAMCP-F2b). Absent →
      ;; defer honestly (recipe refused the inline, or it was never resolved).
      :action/inline-form
      (if-let [p (get-in ctx [:lowered qn])]
        (r/ok (palg/canonicalize p))
        (r/err :needs-source {:qn qn :need :caller-rewrites
                              :recipe :carto/inline-form}))

      :action/let-ok->fsm-pipeline
      (generated-patch :carto/let-ok->fsm-pipeline)

      :action/extract-stage
      (generated-patch :carto/extract-stage)

      :action/split-rebound-symbol
      (generated-patch :carto/split-rebound-symbol)

      :action/infer-coeffects-map
      (generated-patch :carto/infer-coeffects-map)

      :action/pipeline-stage-vector
      (generated-patch :carto/pipeline-stage-vector)

      :action/refactor-pipeline-red-green
      (generated-patch :carto/refactor-pipeline-red-green)

      ;; Attach a contract satellite beside an untouched subject. The evidence
      ;; kind behind the schema rides in the emitted schema's properties, so a
      ;; later sampler can read it back and cap what it may discharge.
      :action/install-contract
      (compile-install-contract action ctx)

      (r/err :unknown-action {:variant (:adt/variant action)}))))

;; =============================================================================
;; 3. GENERATE — the conformal-mapping delta
;; =============================================================================

(defn- resolve-address-file
  [file-of address]
  (case (:addr/kind address)
    :file (:value address)
    :qn   (get file-of (:value address))
    :ns   (get file-of (:value address))
    nil))

(defn- qn-addresses
  [qns]
  (set (map action/qn-address qns)))

(defn conformal-delta
  "Given a passing `action` + `ctx`, compute how the KG/map must change to
   stay conformal with the post-action territory (Map-Territory Discipline,
   mem `20260415135955-586338ad`). PURE — reads injected facts only.

   Reads from `ctx`:
     :callers           map qn -> #{caller-qn}     (impact set source)
     :file-of           map qn -> file-string      (qn → owning file)
     :related-memories  [{:id :asserts-qn ...}]     (decisions/conventions
                        that referenced the touched qn — candidates to
                        supersede when the contract changes)

   Returns:
     {:impact         #{caller-qn ...}      forms that observe the change
      :stale-snippets #{qn ...}             carto forms needing re-scan
      :rescan-files   #{file ...}           files to re-index
      :supersede-edges [{:memory-id :reason :predicted}]  KG edges to write
                        AFTER commit to keep the map from lying}"
  [action ctx]
  (let [qn        (action/primary-qn action)
        callers   (get-in ctx [:callers qn] #{})
        touched   (conj callers qn)
        file-of   (:file-of ctx {})
        addresses (into (action/touched-addresses action)
                        (qn-addresses callers))
        files     (set (keep (partial resolve-address-file file-of) addresses))
        related   (:related-memories ctx [])
        supers   (mapv (fn [m]
                         {:memory-id (:id m)
                          :reason    (str "asserts contract of " (:asserts-qn m qn)
                                          " which " (name (:adt/variant action))
                                          " changes")
                          :predicted :stale})
                       related)]
    {:impact          callers
     :stale-snippets  touched
     :touched-addresses addresses
     :rescan-files    files
     :supersede-edges supers}))

;; =============================================================================
;; 1+2+3 — the plan pipeline
;; =============================================================================

(defn plan
  "Run the full loop for one `action` against `ctx`.

   On a blocking law violation → `(r/err :law-violation {...})`; the bad
   term never reaches compilation.

   Otherwise → `(r/ok verdict)` where verdict is:
     {:action          the Action value
      :law             law/check result {:violations :blocking :ok?}
      :patch           CartoPatch        (nil when :patch-status is err)
      :patch-status    :compiled | the compile error result
      :consequence     {:op-count N :files-touched #{} :executable? bool}
      :move            full move-form source/target/requirement/effect facts
      :conformal-delta the map-update prediction
      :inverse         the undo CartoPatch (snapshot-restore), nil when no
                        pre-state was captured
      :inverse-action  a semantic inverse Action re-lowered against the LIVE
                        territory at undo time (rename only — its inverse IS a
                        reverse-rename, robust to edits made after the commit
                        in a way a frozen snapshot patch is not, AAMCP-F2c)
      :inverse-kind    :reverse-action | :snapshot-patch | :none — what
                        backs `reversible?`, surfaced so a snapshot restore is
                        never silently trusted as a true algebraic inverse
      :reversible?     bool — is the action invertible (action-level inverse
                        OR a captured snapshot patch)?}

   Always returns a Verdict on the ok path even when lowering needs source —
   the law gate + conformal delta are the load-bearing output; the patch is
   best-effort and its status is surfaced, not hidden."
  [action ctx]
  (r/let-ok [ctx (ctxs/validate-ctx ctx)]
   (let [ctx*      (assoc ctx :action action)
        law-res   (law/check ctx*)]
    (if-not (:ok? law-res)
      (r/err :law-violation {:action       action
                             :blocking     (:blocking law-res)
                             :law          law-res
                             :coverage-gap (law/rename-coverage-gap ctx*)})
      (let [patch-res (compile-action action ctx*)
            patch     (when (r/ok? patch-res) (:ok patch-res))
            inv-res   (when patch (invert/inverse-for action patch ctx*))
            inverse   (when (and inv-res (r/ok? inv-res)) (:patch (:ok inv-res)))
            inv-act   (invert/inverse-action action)
            delta     (conformal-delta action ctx*)]
        (r/ok {:action          action
               :law             law-res
               :patch           patch
               :patch-status    (if (r/ok? patch-res) :compiled patch-res)
               :consequence     {:op-count      (if patch (patch/patch-count patch) 0)
                                 :files-touched (if patch (patch/patch-files patch) #{})
                                 :executable?   (boolean patch)}
               :move            (move-details action ctx*)
               :conformal-delta delta
               :inverse         inverse
               :inverse-action  inv-act
               :inverse-kind    (cond inv-act :reverse-action
                                      inverse :snapshot-patch
                                      :else   :none)
               ;; the undo patch when fully captured; otherwise the
               ;; :needs-state error names the ops lacking pre-state.
               :inverse-status  (cond
                                  (nil? patch)            :no-patch
                                  (r/ok? inv-res)         :reversible
                                  :else                   inv-res)
               :reversible?     (boolean (or inv-act inverse))}))))))

;; =============================================================================
;; Contracts
;; =============================================================================

(def CompileResult
  "`compile-action`'s answer: the canonical patch, or a typed refusal."
  [:or [:map [:ok ps/Patch]] [:map [:error :keyword]]])

(def ConformalDelta
  "How the map must change to stay conformal with the post-action territory."
  [:map
   [:impact [:set :string]]
   [:stale-snippets [:set [:maybe :string]]]
   [:touched-addresses [:set action/Address]]
   [:rescan-files [:set :string]]
   [:supersede-edges [:vector [:map [:memory-id :any] [:reason :string]
                               [:predicted [:= :stale]]]]]])

(def Verdict
  "The ok value of `plan`: the plan and its predicted consequence."
  [:map
   [:action action/ActionSchema]
   [:law [:map [:ok? :boolean]]]
   [:patch [:maybe ps/Patch]]
   [:patch-status [:or [:= :compiled] [:map [:error :keyword]]]]
   [:consequence [:map [:op-count [:int {:min 0}]] [:files-touched [:set :string]]
                  [:executable? :boolean]]]
   [:move [:maybe :map]]
   [:conformal-delta ConformalDelta]
   [:inverse [:maybe ps/Patch]]
   [:inverse-action [:maybe action/ActionSchema]]
   [:inverse-kind [:enum :reverse-action :snapshot-patch :none]]
   [:inverse-status [:or [:enum :no-patch :reversible] [:map [:error :keyword]]]]
   [:reversible? :boolean]])

(m/=> compile-action [:=> [:cat action/ActionSchema ctxs/ctx-schema] CompileResult])
(m/=> conformal-delta [:=> [:cat action/ActionSchema ctxs/ctx-schema] ConformalDelta])
(m/=> plan [:=> [:cat action/ActionSchema :any]
            [:or [:map [:ok Verdict]] [:map [:error :keyword]]]])
