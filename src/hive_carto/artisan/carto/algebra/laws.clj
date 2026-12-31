(ns hive-carto.artisan.carto.algebra.laws
  "Patch-algebra laws as data — one seed for property tests, Lean-model
   correspondence, and rendered docs.

   Law shape:
     :law/id           addressable qualified keyword
     :law/category     :monoid | :cancellation | :idempotence
                       | :commutativity | :composition | :subsumption
                       | :conflict
     :law/quantifies   {sym sort} binders; sorts resolve to generators
                       on the test side
     :law/statement    sexpr over this ns's aliases; must hold for all
                       bindings of the quantified syms
     :law/precondition optional guard sexpr; law is vacuous when false
     :law/rewrite?     eligible for the runtime simplifier
     :law/lean         {:theorem sym-or-nil
                        :status :kernel-verified | :not-modeled
                        :note str} — link into the ansatz proof module"
  (:require [hive-carto.artisan.carto.algebra.cancellation :as cancel]
            [hive-carto.artisan.carto.algebra.commute :as commute]
            [hive-carto.artisan.carto.algebra.compose :as compose]
            [hive-carto.artisan.carto.algebra.conflict :as conflict]
            [hive-carto.artisan.carto.algebra.normal-form :as nf]
            [hive-carto.artisan.carto.algebra.subsumption :as subsumption]
            [hive-carto.artisan.carto.kernel.patch :as patch]
            [malli.core :as m]))

(def Law
  "Malli schema for one law entry."
  [:map {:closed true}
   [:law/id :qualified-keyword]
   [:law/category [:enum :monoid :cancellation :idempotence
                   :commutativity :composition :subsumption :conflict]]
   [:law/quantifies [:map-of :symbol :keyword]]
   [:law/statement :any]
   [:law/precondition {:optional true} :any]
   [:law/rewrite? :boolean]
   [:law/preserves-behavior? :boolean]
   [:law/lean [:map {:closed true}
               [:theorem [:maybe :symbol]]
               [:status [:enum :kernel-verified :not-modeled]]
               [:note {:optional true} :string]]]])

(def ObligationEntry
  "Malli schema for one obligation-registry entry, as `register-obligation!`
   documents it. Only `:law/id` is required; `:law/modes` and `:law/tier` are
   read by the formula family, `:law/family` and `:law/preserves-behavior?` by
   the verify producer. The map is open: a family may carry more keys."
  [:map
   [:law/id :qualified-keyword]
   [:law/family {:optional true} :keyword]
   [:law/preserves-behavior? {:optional true} [:maybe :boolean]]
   [:law/modes {:optional true} [:maybe [:set :keyword]]]
   [:law/tier {:optional true} [:maybe [:enum :none :structural :malli :typed :generative :proof]]]])

(def laws
  "All patch-algebra laws, ordered by category.

   :law/preserves-behavior? marks the laws whose statement is a semantic
   EQUIVALENCE between patches — the ones a behaviour-preservation certificate
   can discharge. Order/detection properties (subsumption, conflict) are true
   of the algebra but assert nothing about a rewrite preserving behaviour."
  [{:law/id         :monoid/identity-left
    :law/category   :monoid
    :law/quantifies '{p :patch}
    :law/statement  '(= (patch/concat-patch patch/empty-patch p) p)
    :law/rewrite?   false
    :law/preserves-behavior? true
    :law/lean       {:theorem 'pconcat_nil_left :status :kernel-verified}}

   {:law/id         :monoid/identity-right
    :law/category   :monoid
    :law/quantifies '{p :patch}
    :law/statement  '(= (patch/concat-patch p patch/empty-patch) p)
    :law/rewrite?   false
    :law/preserves-behavior? true
    :law/lean       {:theorem 'pconcat_nil_right :status :kernel-verified}}

   {:law/id         :monoid/associativity
    :law/category   :monoid
    :law/quantifies '{a :patch, b :patch, c :patch}
    :law/statement  '(= (patch/flatten-patch
                         (patch/concat-patch a (patch/concat-patch b c)))
                        (patch/flatten-patch
                         (patch/concat-patch (patch/concat-patch a b) c)))
    :law/rewrite?   false
    :law/preserves-behavior? true
    :law/lean       {:theorem 'pconcat_assoc :status :kernel-verified
                     :note "Lean pconcat is flat List append; flatten-patch is the abstraction map from the concat tree."}}

   {:law/id         :cancellation/add-remove-require
    :law/category   :cancellation
    :law/quantifies '{file :file-path, ns-name :ns-name}
    :law/statement  '(nf/equiv?
                      (patch/concat-patch
                       (patch/carto-patch :patch/add-require
                                          {:file file :ns ns-name :as nil})
                       (patch/carto-patch :patch/remove-require
                                          {:file file :ns ns-name}))
                      patch/empty-patch)
    :law/rewrite?   true
    :law/preserves-behavior? true
    :law/lean       {:theorem 'cancel_pair_scancel :status :kernel-verified
                     :note "Clojure cancels the pair in either order at any distance; the Lean model is direction-faithful (add-then-remove) over adjacent and nested pairs via right-fold scancel."}}

   {:law/id         :cancellation/replace-form-last-wins
    :law/category   :cancellation
    :law/quantifies '{qn :qn, b1 :body, b2 :body}
    :law/statement  '(= [(patch/carto-patch :patch/replace-form
                                            {:qn qn :new-body b2})]
                        (patch/flatten-patch
                         (cancel/simplify
                          (patch/concat-patch
                           (patch/carto-patch :patch/replace-form
                                              {:qn qn :new-body b1})
                           (patch/carto-patch :patch/replace-form
                                              {:qn qn :new-body b2})))))
    :law/rewrite?   true
    :law/preserves-behavior? true
    :law/lean       {:theorem nil :status :not-modeled
                     :note "Shadowing needs op payloads; the Nat op-code model carries none."}}

   {:law/id         :idempotence/simplify
    :law/category   :idempotence
    :law/quantifies '{p :patch}
    :law/statement  '(= (cancel/simplify (cancel/simplify p))
                        (cancel/simplify p))
    :law/rewrite?   false
    :law/preserves-behavior? true
    :law/lean       {:theorem 'scancel_idem :status :kernel-verified}}

   {:law/id         :idempotence/canonicalize
    :law/category   :idempotence
    :law/quantifies '{p :patch}
    :law/statement  '(= (nf/canonicalize (nf/canonicalize p))
                        (nf/canonicalize p))
    :law/rewrite?   false
    :law/preserves-behavior? true
    :law/lean       {:theorem nil :status :not-modeled
                     :note "Cancellation component covered by scancel_idem; anchor-sort idempotence not modeled."}}

   {:law/id           :commutativity/disjoint-resources
    :law/category     :commutativity
    :law/quantifies   '{a :patch, b :patch}
    :law/precondition '(commute/commute? a b)
    :law/statement    '(nf/equiv? (patch/concat-patch a b)
                                  (patch/concat-patch b a))
    :law/rewrite?     false
    :law/preserves-behavior? true
    :law/lean         {:theorem nil :status :not-modeled}}

   {:law/id         :composition/simplify-homomorphism
    :law/category   :composition
    :law/quantifies '{a :patch, b :patch}
    :law/statement  '(nf/equiv? (cancel/simplify
                                 (patch/concat-patch a (cancel/simplify b)))
                                (cancel/simplify (patch/concat-patch a b)))
    :law/rewrite?   false
    :law/preserves-behavior? true
    :law/lean       {:theorem 'scancel_pconcat_norm :status :kernel-verified
                     :note "Simplifying a factor before composing cannot change the composite: simplify is a right fold, so it factors through the parts. Holds only up to nf/equiv?: the Lean scancel cancels the ADJACENT pair, while the Clojure simplifier cancels at a distance, so the two agree on which ops survive but not on their order."}}

   {:law/id           :composition/preserves-concat
    :law/category     :composition
    :law/quantifies   '{a :patch, b :patch}
    :law/precondition '(and (nf/equiv? a patch/empty-patch)
                            (nf/equiv? b patch/empty-patch))
    :law/statement    '(nf/equiv? (patch/concat-patch a b) patch/empty-patch)
    :law/rewrite?     false
    :law/preserves-behavior? true
    :law/lean         {:theorem 'scancel_pconcat_nil :status :kernel-verified
                       :note "The PCCR compositionality lemma: behaviour-preserving patches are closed under concatenation, so a composite inherits its parts' witnesses."}}

   {:law/id         :subsumption/reflexive
    :law/category   :subsumption
    :law/quantifies '{p :patch}
    :law/statement  '(subsumption/subsumes? p p)
    :law/rewrite?   false
    :law/preserves-behavior? false
    :law/lean       {:theorem nil :status :not-modeled}}

   {:law/id         :subsumption/empty-bottom
    :law/category   :subsumption
    :law/quantifies '{p :patch}
    :law/statement  '(subsumption/subsumes? p patch/empty-patch)
    :law/rewrite?   false
    :law/preserves-behavior? false
    :law/lean       {:theorem nil :status :not-modeled}}

   {:law/id           :subsumption/transitive
    :law/category     :subsumption
    :law/quantifies   '{a :patch, b :patch, c :patch}
    :law/precondition '(and (subsumption/subsumes? a b)
                            (subsumption/subsumes? b c))
    :law/statement    '(subsumption/subsumes? a c)
    :law/rewrite?     false
    :law/preserves-behavior? false
    :law/lean         {:theorem nil :status :not-modeled}}

   {:law/id         :conflict/require-oscillation-detected
    :law/category   :conflict
    :law/quantifies '{file :file-path, ns-name :ns-name}
    :law/statement  '(boolean
                      (seq (conflict/conflicts
                            (patch/carto-patch :patch/add-require
                                               {:file file :ns ns-name :as nil})
                            (patch/carto-patch :patch/remove-require
                                               {:file file :ns ns-name}))))
    :law/rewrite?   false
    :law/preserves-behavior? false
    :law/lean       {:theorem nil :status :not-modeled}}

   {:law/id         :conflict/merge-safe-iff-conflict-free
    :law/category   :conflict
    :law/quantifies '{a :patch, b :patch}
    :law/statement  '(= (empty? (conflict/conflicts a b))
                        (contains? (compose/merge-patches a b) :ok))
    :law/rewrite?   false
    :law/preserves-behavior? false
    :law/lean       {:theorem nil :status :not-modeled}}])

(def by-id
  "law-id -> law."
  (into {} (map (juxt :law/id identity)) laws))

(defonce ^:private obligation-index
  (atom {}))

(defn register-obligation!
  "Register one obligation entry under its `:law/id`. Entry shape:
   {:law/id :law/family :law/preserves-behavior? :law/tier}. `:law/tier` is
   read only for families other than :patch-algebra, whose tier is computed
   from the law itself. Idempotent by id; returns the entry."
  [{:law/keys [id] :as entry}]
  (swap! obligation-index assoc id entry)
  entry)

(defn register-obligations!
  "Register every entry of `entries`. Returns the count."
  [entries]
  (run! register-obligation! entries)
  (count entries))

(defn deregister-obligation!
  "Inverse of `register-obligation!`: remove the entry registered under `id`
   and answer it, or nil (a no-op) when nothing declares `id`. Lets a caller
   that admitted an obligation (a test, an undone admission) restore the
   registry it found."
  [id]
  (let [[old _] (swap-vals! obligation-index dissoc id)]
    (get old id)))

(defn registered-obligation
  "Registered obligation entry for `id`, or nil when nothing declares it."
  [id]
  (get @obligation-index id))

(defn registered-obligations
  "Every registered obligation entry, keyed by id."
  []
  @obligation-index)

(defn obligations-for-mode
  "Registered obligation ids whose `:law/modes` admit `mode`. An entry with no
   `:law/modes` is admitted under every mode."
  [mode]
  (into #{}
        (keep (fn [[id {:law/keys [modes]}]]
                (when (or (nil? modes) (contains? modes mode)) id)))
        @obligation-index))

(register-obligations!
  (map (fn [l] {:law/id (:law/id l)
                :law/family :patch-algebra
                :law/preserves-behavior? (:law/preserves-behavior? l)})
       laws))

(defn by-category
  "Laws in category `k`."
  [k]
  (filterv #(= k (:law/category %)) laws))

(defn kernel-verified
  "Laws whose Lean counterpart is kernel-verified in proofs/patch_algebra.clj."
  []
  (filterv #(= :kernel-verified (get-in % [:law/lean :status])) laws))

(defn law->tier
  "Certificate Tier a law can currently discharge, given `proofs` — the ansatz
   proof-artifact index {law-id -> artifact-ref}.

   ONLY an ansatz proof artifact mints :proof. A behaviour-preserving law with
   no artifact discharges :generative (the all-laws-hold suite exercises it).
   A law that asserts no behaviour preservation discharges :none.

   The Lean slot (:law/lean) is CORROBORATION, never a tier source — see
   `lean-corroborated?`. Absent an artifact index, nothing reaches :proof."
  ([law] (law->tier law {}))
  ([law proofs]
   (cond
     (not (:law/preserves-behavior? law))    :none
     (contains? proofs (:law/id law))        :proof
     :else                                   :generative)))

(defn lean-corroborated?
  "True iff a second, independent prover (Lean) also kernel-verified this law.
   Corroboration only — it does not raise the certificate tier."
  [law]
  (= :kernel-verified (get-in law [:law/lean :status])))

(defn preserving
  "Laws whose statement is a behaviour-preserving equivalence."
  []
  (filterv :law/preserves-behavior? laws))

(defn obligations-at-tier
  "law-ids whose `law->tier` under proof-artifact index `proofs` is exactly `tier`."
  ([tier] (obligations-at-tier tier {}))
  ([tier proofs]
   (into #{} (comp (filter #(= tier (law->tier % proofs))) (map :law/id)) laws)))

(defn model-only
  "Laws with no Lean counterpart (implementation-only surface)."
  []
  (filterv #(= :not-modeled (get-in % [:law/lean :status])) laws))

(m/=> by-category [:=> [:cat :keyword] [:vector Law]])

(m/=> kernel-verified [:=> [:cat] [:vector Law]])

(m/=> model-only [:=> [:cat] [:vector Law]])

(defn compile-law
  "Compile a law into a predicate of one bindings map {sym value}.
   Returns true vacuously when :law/precondition is present and false."
  [{:law/keys [statement precondition quantifies]}]
  (let [syms (vec (keys quantifies))]
    (binding [*ns* (the-ns 'hive-carto.artisan.carto.algebra.laws)]
      (eval `(fn [{:syms [~@syms]}]
               ~(if precondition
                  `(or (not ~precondition) (boolean ~statement))
                  `(boolean ~statement)))))))

(m/=> register-obligation! [:=> [:cat ObligationEntry] ObligationEntry])

(m/=> register-obligations! [:=> [:cat [:sequential ObligationEntry]] :int])

(m/=> deregister-obligation! [:=> [:cat :any] [:maybe ObligationEntry]])

(m/=> registered-obligation [:=> [:cat :any] [:maybe ObligationEntry]])

(m/=> registered-obligations [:=> [:cat] [:map-of :qualified-keyword ObligationEntry]])

(m/=> obligations-for-mode [:=> [:cat [:maybe :keyword]] [:set :qualified-keyword]])

(m/=> law->tier [:function [:=> [:cat Law] [:enum :none :generative :proof]] [:=> [:cat Law [:map-of :any :any]] [:enum :none :generative :proof]]])

(m/=> lean-corroborated? [:=> [:cat Law] :boolean])

(m/=> obligations-at-tier [:function [:=> [:cat :keyword] [:set :qualified-keyword]] [:=> [:cat :keyword [:map-of :any :any]] [:set :qualified-keyword]]])

(m/=> preserving [:=> [:cat] [:vector Law]])

(m/=> compile-law [:=> [:cat Law] ifn?])