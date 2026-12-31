(ns hive-carto.cartography.verify.producer
  "Producer boundary: fold ALREADY-RUN verdicts into a Certificate.

   Proves nothing itself — it reads the evidence the ladder and the
   verify-isomorphism/emit-types passes already produced, and lifts it into the
   certificate algebra. The tier a patch earns is the highest CONTIGUOUS rung
   discharged from the bottom of the ladder up: a gap is a ceiling.

   Not opted into CARTO-VERIFY rung 3: Typed Clojure 1.4 does not finish
   checking `certify-patch` within 10 minutes. an earlier design decision."
  (:require
   [hive-carto.artisan.action-algebra.commit :as commit]
   [hive-carto.artisan.carto.algebra.laws :as laws]
   [hive-carto.cartography.verify.certificate :as cert]
   [hive-carto.cartography.verify.schema :as vschema]
   [malli.core :as m]
   [hive-carto.artisan.carto.kernel.patch :as patch]
   [hive-carto.cartography.verify.vocabulary :as vocab]))

(def ladder-order
  "Rungs bottom-up (the contiguous strengthening ladder from verify.vocabulary).
   Tier is the highest CONTIGUOUS :ok prefix of this chain; orthogonal facets
   (:ladder? false, e.g. :model-check) are excluded so a :skip there never caps."
  (vocab/ladder-order))

(defn result->status
  "hive-dsl Result -> VerifyStatus. nil (rung never ran) => :skip."
  [res]
  (cond
    (nil? res)              :skip
    (contains? res :ok)     :ok
    (contains? res :error)  :fail
    :else                   :skip))

(defn status-meet
  "Pointwise meet of two VerifyStatus values: a :fail from either side stands,
   :ok needs at least one side to have run clean, :skip only when neither ran."
  [a b]
  (cond
    (or (= :fail a) (= :fail b)) :fail
    (or (= :ok a) (= :ok b))     :ok
    :else                        :skip))

(defn ladder->statuses
  "run-ladder LadderReport -> statuses map. Only verifier keys that name a
   ladder tier carry evidence; others (:kondo) are dropped. Two reports for the
   same rung fold by `status-meet`, so a :fail is never overwritten by a later
   :ok (the fold is fail-closed, not last-write-wins)."
  [ladder]
  (transduce (comp (filter (comp (set ladder-order) :key))
                   (map (fn [{:keys [key status]}] {key status})))
             (completing (partial merge-with status-meet))
             {}
             (:reports ladder)))

(defn ladders->statuses
  "Fold MANY LadderReports (one per verified target) into a single statuses map
   by pointwise `status-meet`: a rung passes only when no target failed it."
  [ladders]
  (reduce (fn [acc ladder]
            (merge-with status-meet acc (ladder->statuses ladder)))
          {}
          ladders))

(defn iso->status
  "verify-isomorphism Result -> VerifyStatus, reading the GRAPH verdict and not
   merely whether the call itself returned:

     :isomorphic? true        -> :ok    the call graph was preserved
     :isomorphic? false       -> :fail  the graph moved — a structural refutation
     :isomorphic? :unverified -> :skip  the baseline-free branch: the pre-tx
                                         snapshot held zero edges, so new-edge /
                                         orphaned-re-export could not be compared
                                         at all. It PROVED nothing; it must cap
                                         the structural rung, never read as :ok.
     r/err                    -> :fail
     nil / ok without an :isomorphic? key -> :skip

   The `:unverified` case is why this is not `(false? isomorphic?)`: an
   abstention that reads as success one hop upstream is exactly the fail-open
   shape the certificate algebra must refuse."
  [iso]
  (let [status (result->status iso)]
    (if (= :ok status)
      (case (get-in iso [:ok :isomorphic?])
        true  :ok
        false :fail
        :skip)
      status)))

(defn structural-status
  "Fold the iso witness with any structural-keyed ladder rung into the final
   `:structural` status. The iso check is the AUTHORITATIVE structural witness
   for a patch (call-graph isomorphism); a structural-keyed ladder rung may
   REFUTE it — a `:fail` stands — but its `:ok` must never launder an iso
   abstention (`:skip`) up to `:ok`.

   This exists because `status-meet` is ok-dominant: a plain
   `(merge-with status-meet {:structural :skip} {:structural :ok})` would yield
   `:ok`, passing a rung the isomorphism check could not verify. Flooring on the
   iso status instead keeps an unprovable isomorphism a ceiling."
  [iso-st ladder-structural]
  (if (= :fail ladder-structural) :fail iso-st))

(def structural-witnesses
  "Evidence streams that may be AUTHORITATIVE for the `:structural` rung.

     :iso     the call-graph isomorphism check (the default)
     :ladder  the ladder's own `:structural` rung — for a producer whose
              pipeline runs no isomorphism check at ANY phase"
  #{:iso :ladder})

(defn witnessed-structural-status
  "`:structural` status under the named witness. `witness` nil means `:iso`;
   any key outside `structural-witnesses` throws.

   Under `:ladder` the rung stands on the ladder alone — an absent rung is
   `:skip`, never `:ok`. A `:fail` from an iso supplied anyway still refutes:
   naming a witness may relax what PASSES, never suppress a refutation."
  [witness iso ladder-structural]
  (case (or witness :iso)
    :iso    (structural-status (iso->status iso) ladder-structural)
    :ladder (if (= :fail (iso->status iso))
              :fail
              (or ladder-structural :skip))))

(defn highest-contiguous-tier
  "Highest rung reached walking `ladder-order` from the bottom while each rung
   is :ok. The FIRST non-:ok rung is the ceiling — a skipped rung never passes,
   it caps. Empty/immediately-blocked => :none."
  [statuses]
  (reduce (fn [acc rung]
            (if (= :ok (get statuses rung))
              rung
              (reduced acc)))
          :none
          ladder-order))

(defn statuses->verdict
  "A :fail anywhere refutes. No rung discharged at all is :unknown. Otherwise
   the evidence stands: :proven."
  [statuses tier]
  (cond
    (some #(= :fail %) (vals statuses)) :refuted
    (= :none tier)                      :unknown
    :else                               :proven))

(defn certify
  "Certificate from normalized rung `statuses`, `anchors` and `obligations`.
   `evidence` is opaque provenance carried through untouched."
  [{:keys [statuses anchors obligations evidence]}]
  (let [statuses (or statuses {})
        tier     (highest-contiguous-tier statuses)]
    {:tier        tier
     :verdict     (statuses->verdict statuses tier)
     :obligations (set obligations)
     :anchors     (set anchors)
     :evidence    (merge {:statuses statuses} evidence)}))

(defn obligation-tier
  "Tier one declared obligation can discharge under `proofs`, or nil when `id`
   names no registered law.

   Patch-algebra laws inherit their own proof tier; other families declare
   theirs. An ansatz proof artifact lifts either kind to :proof."
  [id proofs]
  (when-let [ob (laws/registered-obligation id)]
    (cond
      (contains? proofs id)               :proof
      (= :patch-algebra (:law/family ob)) (laws/law->tier (laws/by-id id) proofs)
      :else                               (or (:law/tier ob) :none))))

(defn unknown-obligations
  "Declared ids that name no registered law.

   A certificate must never quietly count one of these as a law it merely has
   no proof for: an unproven law is a measured shortfall, an unresolvable id is
   a claim nothing can measure."
  [obligations]
  (into #{} (remove laws/registered-obligation) obligations))

(defn obligations->tier
  "Tier the DECLARED laws can justify on their own: the meet (weakest) of each
   law's own tier. No declared law => :none (no law-witness at all), and an
   unresolvable id contributes :none while `unknown-obligations` reports it.

   This is the 'prove the atoms once, instances inherit' half of the frame: if a
   recipe declares it applied law L and ansatz has proven L, the patch inherits
   L's :proof witness without re-running a prover."
  [obligations proofs]
  (if (seq obligations)
    (reduce (fn [acc law-id]
              (cert/meet-tier acc (or (obligation-tier law-id proofs) :none)))
            :proof
            obligations)
    :none))

(defn certify-evidence
  "Certificate from evidence alone — no patch required.

   Two independent witnesses are available and the subject earns the STRONGER
   of them: the ladder rungs actually discharged (`statuses`), and the proof
   tier of the laws it declares it instantiates (`obligations` under `proofs`).
   A :fail in the ladder refutes outright, whatever the tier.

   Declared ids naming no registered law are reported under
   :evidence :unknown-obligations and contribute nothing to the tier."
  [{:keys [statuses anchors obligations proofs evidence]}]
  (let [statuses    (or statuses {})
        obligations (set obligations)
        unknown     (unknown-obligations obligations)
        ladder-tier (highest-contiguous-tier statuses)
        law-tier    (obligations->tier obligations (or proofs {}))
        tier        (if (>= (long (cert/tier-rank ladder-tier))
                            (long (cert/tier-rank law-tier)))
                      ladder-tier
                      law-tier)]
    {:tier        tier
     :verdict     (statuses->verdict statuses tier)
     :obligations obligations
     :anchors     (set anchors)
     :evidence    (merge {:statuses    statuses
                          :ladder-tier ladder-tier
                          :law-tier    law-tier}
                         (when (seq unknown) {:unknown-obligations unknown})
                         evidence)}))

(defn patch->certificate
  "Certificate for a LEAF `patch` from evidence already gathered. Proves nothing
   new — it reads verdicts the ladder and the iso/emit-types passes produced.

   `iso` is a verify-isomorphism Result, `types` an emit-types Result, `ladder`
   a run-ladder LadderReport whose rung reports feed the remaining tiers.
   Overlapping evidence is combined by `status-meet`, so a ladder :fail is
   never laundered by a direct :ok. The `:structural` rung is decided by
   `structural-witness` (default `:iso`, see `structural-witnesses`): under
   `:iso` the isomorphism check is AUTHORITATIVE and folds through
   `structural-status`, so a ladder rung can refute it but cannot launder an
   iso abstention up to :ok. `obligations` are the law-ids the patch's PRODUCER
   (a recipe) declares it applied. `proofs` is the ansatz proof-artifact index
   {law-id -> artifact-ref}. Anchors are the qns the patch touches."
  [patch {:keys [iso types ladder proofs obligations evidence structural-witness]}]
  (let [ladder-statuses (ladder->statuses ladder)]
    (certify-evidence
     {:statuses    (-> (merge-with status-meet
                                   {:malli (result->status types)}
                                   (dissoc ladder-statuses :structural))
                       (assoc :structural
                              (witnessed-structural-status
                               structural-witness
                               iso
                               (:structural ladder-statuses))))
      :anchors     (commit/touched-qns patch)
      :obligations obligations
      :proofs      proofs
      :evidence    (merge {:structural-witness (or structural-witness :iso)}
                          evidence)})))

(defn certify-patch
  "Certificate for a patch TREE — the functor image of the patch monoid.

   `evidence-for` maps a LEAF patch to its evidence bundle
   ({:iso :types :obligations :proofs :evidence}).

   Structural, not re-derived: a compound patch is certified by composing the
   certificates of its parts, never by pooling their evidence. Pooling is LOSSY
   — it forgets what each part individually established (a part proven by the
   ladder and a part proven by a law would pool to no evidence at all), and it
   breaks the homomorphism `certify(concat A B) = compose(certify A, certify B)`
   that lets composites inherit their witness for free.

   The empty patch changes nothing, so it is vacuously behaviour-preserving:
   it certifies to `identity-certificate`, the unit of compose."
  [p evidence-for]
  (case (:adt/variant p)
    :patch/empty  cert/identity-certificate
    :patch/concat (cert/certify-all
                   (map #(certify-patch % evidence-for) (:patches p)))
    (patch->certificate p (evidence-for p))))

(m/=> result->status [:=> [:cat [:maybe :map]] vschema/VerifyStatus])
(m/=> iso->status [:=> [:cat [:maybe :map]] vschema/VerifyStatus])
(m/=> highest-contiguous-tier [:=> [:cat [:map-of :keyword vschema/VerifyStatus]] vschema/Tier])
(m/=> statuses->verdict [:=> [:cat [:map-of :keyword vschema/VerifyStatus] vschema/Tier] vschema/Verdict])
(m/=> certify [:=> [:cat :map] vschema/Certificate])