;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.law
  "Action Algebra — guardrails: the L3 stratification invariants made
   EXECUTABLE.

   `Stratification-as-Design` (mem `20260415135102-1d300fdc`) lists the
   invariants every sound program obeys:

     1. Purity flows inward     — effects live at the edge, not the core.
     2. Dependencies flow inward — outer knows inner; inner knows nothing out.
     3. Seams are minimal.
     4. Data is inert.
     5. Effects are explicit.

   Today those live as PROSE an agent recalls and tries to honour. Here
   they become predicates over a context value. An Action that would
   violate invariant 1 or 2 does not get lowered to a patch — the bad
   term is *unrepresentable as an applied change*, not merely warned about.
   That is the difference the north-star calls for (mem
   `20260520202011-4178524b`): laws, not advice.

   PURE. A `Law` is `{:law/id :law/severity :law/doc :law/check}` where
   `:law/check` is `(fn [ctx] -> [violation ...])`. All territory facts
   (effect-sets, tiers, requires, callers) arrive pre-resolved in `ctx`,
   injected by `action-algebra.core` from the carto store. This ns reads
   nothing and writes nothing — it is the calculation between two
   boundaries, which keeps every law unit-testable with a literal map.

   Effect vocabulary is shared with `cartography.detectors.purity-taint`
   (`impure-roots` → #{:state :io :clock :network}) so the algebra and the
   detector cannot drift (canonical-identity principle, mem
   `20260427144117`)."
  (:require [hive-carto.artisan.action-algebra.action :as action]
            [hive-carto.artisan.carto.kernel.patch :as patch]
            [clojure.set :as set]
            [malli.core :as m]))

;; =============================================================================
;; Context contract
;; =============================================================================

;; A law `ctx` is a plain map. The keys a law may read:
;;
;;   :action          the Action value under test
;;   :effect-set      map qn-string -> #{:state :io :clock :network}
;;                    (from cartography.detectors.purity-taint)
;;   :tier            map qn-string -> int. LOWER = more inner / more stable
;;                    (from cartography.detectors.tier-hint). The pure core
;;                    is the smallest tier; the IO boundary the largest.
;;   :requires        map file-string -> #{required-ns-string}
;;   :callers         map qn-string -> #{caller-qn-string}
;;   :pure-core-tier  int below which NO effect call may live (default 0)
;;
;; Missing facts must degrade to "cannot prove a violation" (empty vec),
;; never to a false positive — a guardrail that fires on absent data
;; becomes a guardrail agents route around (detection-first principle,
;; mem `20260430000034`).

(def ^:const default-pure-core-tier
  "Tiers at or below this are the pure core: an effect-bearing form here is
   a stratification violation. Configurable per-project via ctx."
  0)

(defn- violation
  [law-id severity detail anchor]
  {:law/id        law-id
   :law/severity  severity
   :violation/detail detail
   :violation/anchor anchor})

(defn- abstain
  "A surfaced, NON-blocking signal that a law could not be EVALUATED for lack
   of facts (e.g. `:tier` unknown). Distinct from a clean pass: a pass means
   `proven safe`, an abstention means `unproven — facts missing`. Visible in
   `:violations` (so the dark guardrail is loud, not silent — loud-on-unknown,
   kanban 0cb7be0f) but never blocks lowering, preserving the no-false-positive
   contract. `:info` severity keeps `blocking?` false; `:status :abstained`
   lets consumers tell it apart from `:unimplemented` staged stubs."
  [law-id detail anchor]
  {:law/id        law-id
   :law/severity  :info
   :law/status    :abstained
   :violation/detail detail
   :violation/anchor anchor})

;; =============================================================================
;; Law 1 — effect-flows-inward (the keystone, fully implemented)
;; =============================================================================

(defn- tier-of [ctx qn]
  (get (:tier ctx) qn))

(defn- effects-of [ctx qn]
  (get (:effect-set ctx) qn #{}))

(defn- required-of
  "Namespaces the form `qn` depends on (resolved in `ctx :requires`)."
  [ctx qn]
  (get (:requires ctx) qn #{}))

(defn check-effect-flows-inward
  "Invariant 1: an effect may not be pushed INTO a stratum at or below the
   pure core. A verb passes when the stratum it lands effects in is
   strictly OUTER than `:pure-core-tier`.

   - `extract-effect-to-boundary`/`make-pure` REMOVE effects from the core →
     always satisfy (we verify the boundary tier really is outer when known).
   - `move-form` of an effect-bearing form INTO an inner tier → VIOLATION.
   - Other verbs don't relocate effects → no obligation here.

   Never SILENTLY passes on missing facts: when an obligated verb cannot be
   proven safe because `:tier` is unknown, it emits a surfaced (non-blocking)
   `abstain` so the dark guardrail is visible (loud-on-unknown, kanban
   0cb7be0f). A clean `[]` now means `proven safe`, not `couldn't tell`."
  [{:keys [action] :as ctx}]
  (let [core-tier (get ctx :pure-core-tier default-pure-core-tier)
        qn        (action/primary-qn action)
        effects   (effects-of ctx qn)]
    (case (:adt/variant action)
      ;; Hoisting effects out: prove the boundary is genuinely more-outer than
      ;; the source. Both tiers known + boundary inner → violation; both known +
      ;; boundary outer → proven pass; either tier unknown → abstain (loud).
      :action/extract-effect-to-boundary
      (let [src  (tier-of ctx qn)
            bnd  (tier-of ctx (:boundary-ns action))]
        (cond
          (and src bnd (<= bnd src))
          [(violation action/law-effect-flows-inward :critical
                      (str "boundary-ns tier " bnd " is not outer than source tier "
                           src " — this hoists effects INWARD, not outward")
                      {:qn qn :boundary-ns (:boundary-ns action)})]

          (and src bnd) []                       ; proven: boundary is outer

          :else
          [(abstain action/law-effect-flows-inward
                    (str "cannot verify effects flow OUTWARD: tier unknown for "
                         (cond (nil? src) (str "source " qn)
                               (nil? bnd) (str "boundary-ns " (:boundary-ns action)))
                         " — resolve :tier to arm this law")
                    {:qn qn :boundary-ns (:boundary-ns action)
                     :missing (cond-> [] (nil? src) (conj :src-tier)
                                         (nil? bnd) (conj :bnd-tier))})]))

      ;; Relocating a form carrying effects: destination in pure core → reject;
      ;; destination known-outer → proven pass; destination tier unknown →
      ;; abstain (loud). A form with NO effects has no inward-effect risk → pass.
      :action/move-form
      (let [dst (tier-of ctx (:to-file action))]
        (cond
          (and (seq effects) dst (<= dst core-tier))
          [(violation action/law-effect-flows-inward :critical
                      (str qn " carries effects " effects
                           " and would move into pure-core tier " dst)
                      {:qn qn :to-file (:to-file action) :effects effects})]

          (and (seq effects) dst) []             ; proven: destination is safe

          (seq effects)
          [(abstain action/law-effect-flows-inward
                    (str qn " carries effects " effects " but destination tier is "
                         "unknown (" (:to-file action) ") — cannot prove it isn't "
                         "pure-core; resolve :tier")
                    {:qn qn :to-file (:to-file action) :effects effects
                     :missing [:dst-tier]})]

          :else []))                             ; no effects → no obligation

      ;; make-pure removes effects from the core — satisfies by intent.
      :action/make-pure   []
      :action/rename-symbol []
      :action/inline-form []
      [])))

;; =============================================================================
;; Laws 2-3 — seams declared, checks staged (loud stubs)
;; =============================================================================

(defn check-deps-flow-inward
  "Invariant 2: outer strata depend on inner, never the reverse. The form's
   new home (the destination ns/file) sits at some tier; every ns the form
   `requires` must be at the same tier or INNER (`tier <= dst`). A required
   ns that is more OUTER than the destination is an inward-pointing
   dependency — a violation.

   Obligated only for the relocating verbs:
   - `move-form`  — destination key is `:to-file` (a PATH; the tier map
     aliases it, matching effect-flows-inward's move-form lookup).
   - `extract-effect-to-boundary` — destination key is `:boundary-ns`.

   Degrades safely (detection-first): a form with NO resolved requires has
   nothing to prove → clean `[]`. When there ARE requires but `:tier` is
   unknown for the destination or any required ns, emit a loud, non-blocking
   `abstain` — never a false positive."
  [{:keys [action] :as ctx}]
  (let [qn      (action/primary-qn action)
        dst-key (case (:adt/variant action)
                  :action/move-form                  (:to-file action)
                  :action/extract-effect-to-boundary (:boundary-ns action)
                  nil)
        reqs    (required-of ctx qn)]
    (if (or (nil? dst-key) (empty? reqs))
      []                                   ; not obligated / nothing to prove
      (let [dst     (tier-of ctx dst-key)
            req->t  (into {} (map (juxt identity #(tier-of ctx %))) reqs)
            unknown (into [] (keep (fn [[n t]] (when (nil? t) n))) req->t)
            outer   (into [] (keep (fn [[n t]] (when (and t dst (> t dst)) n))) req->t)]
        (cond
          (seq outer)
          [(violation action/law-deps-flow-inward :critical
                      (str qn " lands at tier " dst " but depends on more-outer ns "
                           outer " (tier " (mapv req->t outer) ") — dependencies must "
                           "flow INWARD (destination tier >= every required-ns tier)")
                      {:qn qn :dst dst-key :dst-tier dst :outer-deps outer})]

          (or (nil? dst) (seq unknown))
          [(abstain action/law-deps-flow-inward
                    (str "cannot verify deps flow inward for " qn ": "
                         (if (nil? dst)
                           (str "destination tier unknown (" dst-key ")")
                           (str "tier unknown for required ns " unknown))
                         " — resolve :tier/:requires to arm this law")
                    {:qn qn :dst dst-key
                     :missing (cond-> [] (nil? dst)      (conj :dst-tier)
                                         (seq unknown)   (conj :req-tier))})]

          :else [])))))

(defn rename-coverage-gap
  "The callers a rename's lowered patch leaves unrewritten. For a
   rename-symbol whose `ctx` carries both the known callers (`:callers`) and
   the lowered patch (`:lowered`), diff the caller set against the qns the
   patch rewrites: {:known :rewritten :missing} when a known caller is
   missing, else nil. The renamed qn itself (a recursive self-call) is never
   a missed caller, and absent facts prove nothing."
  [{:keys [action] :as ctx}]
  (when (= :action/rename-symbol (:adt/variant action))
    (let [qn    (action/primary-qn action)
          known (disj (set (get-in ctx [:callers qn])) qn)
          p     (get-in ctx [:lowered qn])]
      (when (and p (seq known))
        (let [rewritten (disj (into #{} (keep :qn) (patch/flatten-patch p)) qn)
              missing   (set/difference known rewritten)]
          (when (seq missing)
            {:known known :rewritten rewritten :missing missing}))))))

(defn check-behavior-preserved
  "Invariant (behaviour preservation for refactors): the post-state must be
   observationally equal to the pre-state. This CANNOT be decided here —
   `carto-editing.behavior-iso` snapshots var bindings PRE/POST patch, so the
   check is inherently POST-apply, while this law runs PRE-lowering. The real
   check therefore lives in `commit!` (commit.clj): it runs by default for
   behaviour-preserving verbs (ctx `:verify-behavior?` overrides on/off),
   delegates to `behavior-iso/verify-iso-and-behavior`, and rolls back on a
   confirmed divergence. Here we emit a DEFERRED, non-blocking marker so the
   obligation is honest + visible, not a silent skip.

   One part IS decidable before lowering: a rename whose pre-built patch
   leaves a known caller unrewritten cannot preserve behaviour. That
   `rename-coverage-gap` is a BLOCKING violation (`:violation/kind
   :rename/coverage-gap`)."
  [{:keys [action] :as ctx}]
  (let [qn  (action/primary-qn action)
        gap (rename-coverage-gap ctx)]
    (cond-> [{:law/id           action/law-behavior-preserved
              :law/severity     :info
              :law/status       :deferred-post-compile
              :violation/detail "behavior-preserved is verified POST-apply in commit! (runs by default; ctx :verify-behavior? overrides) via behavior-iso/verify-iso-and-behavior"
              :violation/anchor {:qn qn}}]
      gap
      (conj (assoc (violation action/law-behavior-preserved :critical
                              (str "rename of " qn " rewrites " (count (:rewritten gap))
                                   " of " (count (:known gap)) " known callers; not rewritten: "
                                   (pr-str (sort (:missing gap))))
                              {:qn qn :coverage-gap gap})
                   :violation/kind :rename/coverage-gap)))))

;; =============================================================================
;; Registry + runner
;; =============================================================================

(def registry
  "law-id → Law map. Open for extension (add a verb → add its laws here).

   Each :law/check holds the VAR, not its fn value, so a reload of a check
   takes effect through this map (the var-seam gate)."
  {action/law-effect-flows-inward
   {:law/id       action/law-effect-flows-inward
    :law/severity :critical
    :law/doc      "Effects may not be pushed at or below the pure core."
    :law/check    #'check-effect-flows-inward}

   action/law-deps-flow-inward
   {:law/id       action/law-deps-flow-inward
    :law/severity :critical
    :law/doc      "Inner strata must not depend on outer strata."
    :law/check    #'check-deps-flow-inward}

   action/law-behavior-preserved
   {:law/id       action/law-behavior-preserved
    :law/severity :critical
    :law/doc      "Refactors must preserve observable behaviour."
    :law/check    #'check-behavior-preserved}})

(defn- blocking?
  "A violation blocks lowering iff it is a GENUINE :critical violation — one
   carrying NO `:law/status`. Every surfaced-but-non-blocking signal tags a
   status (`:abstained` = facts missing, `:deferred-post-compile` = checked
   at commit!, the legacy `:unimplemented` = staged stub), so the seam stays
   honest without halting the keystone vertical. `violation` mints critical
   blockers with no status; `abstain` and the deferred markers all set one."
  [v]
  (and (= :critical (:law/severity v))
       (nil? (:law/status v))))

(defn check
  "Run every law obligated by `(:action ctx)` against `ctx`.

   Returns `{:violations [...] :blocking [...] :ok? bool}`:
     :violations  every violation surfaced (including :info staged stubs)
     :blocking    the subset that forbids lowering this Action to a patch
     :ok?         true iff nothing blocking fired

   Unknown law-ids in the obligation list are skipped (forward-compatible
   with verbs whose laws aren't registered yet)."
  [{:keys [action] :as ctx}]
  (let [law-ids    (action/laws-for action)
        violations (into []
                         (mapcat (fn [law-id]
                                   (when-let [law (get registry law-id)]
                                     ((:law/check law) ctx))))
                         law-ids)
        blocking   (filterv blocking? violations)]
    {:violations violations
     :blocking   blocking
     :ok?        (empty? blocking)}))

;; =============================================================================
;; Contracts
;; =============================================================================

(def LawCtx
  "The ctx a law reads: the territory facts plus the `:action` under check.
   Every fact is optional; an absent one is 'cannot prove', never an error."
  [:map
   [:action {:optional true} [:maybe action/ActionSchema]]
   [:pure-core-tier {:optional true} :int]
   [:tier {:optional true} [:map-of :string :int]]
   [:effect-set {:optional true} [:map-of :string [:set :keyword]]]
   [:requires {:optional true} [:map-of :string [:set :string]]]
   [:callers {:optional true} [:map-of :string [:set :string]]]])

(def Violation
  "One surfaced law signal: a blocking violation, an abstention, or a
   deferred marker."
  [:map
   [:law/id :keyword]
   [:law/severity [:enum :critical :info]]
   [:law/status {:optional true} [:enum :abstained :deferred-post-compile :unimplemented]]
   [:violation/detail :string]
   [:violation/anchor :map]])

(m/=> check-effect-flows-inward [:=> [:cat LawCtx] [:vector Violation]])
(m/=> check-deps-flow-inward [:=> [:cat LawCtx] [:vector Violation]])
(m/=> rename-coverage-gap [:=> [:cat LawCtx]
                           [:maybe [:map [:known [:set :string]] [:rewritten [:set :string]]
                                    [:missing [:set :string]]]]])
(m/=> check-behavior-preserved [:=> [:cat LawCtx] [:vector Violation]])
(m/=> check [:=> [:cat LawCtx]
             [:map [:violations [:vector Violation]] [:blocking [:vector Violation]]
              [:ok? :boolean]]])
