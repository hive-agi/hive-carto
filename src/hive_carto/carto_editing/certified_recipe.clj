(ns hive-carto.carto-editing.certified-recipe
  "The PCCR morphism made concrete: recipe : Spec -> (Patch x Certificate).

   Runs a registered recipe, then certifies the patch it produced against the
   evidence already gathered and the laws the recipe declares it applied.
   Certificates compose exactly as patches do (functor law), so composing
   certified recipes needs no new proving.

   `gate` is the loud-refusal boundary: a certificate that did not reach the
   requested tier REFUSES, it never silently applies."
  (:require
   [hive-dsl.result :as r]
   [hive-carto.artisan.carto.kernel.patch :as patch]
   [hive-carto.carto-editing.recipe :as recipe]
   [hive-carto.cartography.verify.certificate :as cert]
   [hive-carto.cartography.verify.producer :as prod]
   [hive-carto.cartography.verify.schema :as vschema]
   [malli.core :as m]))

(def CertifiedPatch
  "What a certified recipe run yields: the patch AND its witness."
  [:map {:closed true}
   [:patch :any]
   [:certificate vschema/Certificate]])

(defn recipe-obligations
  "law-ids the registered recipe declares its rewrite instantiates. Empty when
   the recipe declares none — a recipe claims no law by default."
  [recipe-name]
  (set (:obligations (recipe/get-recipe recipe-name))))

(defn certify-run
  "Certify an already-produced `patch` for `recipe-name` against `evidence`
   ({:iso :types :proofs :evidence}). The recipe's declared obligations are
   attached to every leaf: the recipe asserts its rewrite is an instance of
   those laws, so each op it emitted inherits them."
  [recipe-name patch evidence]
  (let [obligations (recipe-obligations recipe-name)
        ev-for      (fn [_leaf] (assoc evidence :obligations obligations))]
    (prod/certify-patch patch ev-for)))

(defn run-certified
  "Run recipe `recipe-name` and return {:patch _ :certificate _} as a Result.
   Propagates the recipe's own {:error _} unchanged."
  [recipe-name params evidence]
  (let [p (recipe/run-recipe recipe-name params)]
    (if (:error p)
      (r/err :recipe/failed {:recipe recipe-name :cause (:error p)})
      (r/ok {:patch       p
             :certificate (certify-run recipe-name p evidence)}))))

(defn compose-certified
  "Compose certified runs: patches concat, certificates compose. The functor law
   guarantees the composed certificate equals certifying the concatenated patch,
   so no part is re-proven."
  [certified]
  {:patch       (apply patch/concat-patch (map :patch certified))
   :certificate (cert/certify-all (map :certificate certified))})

(defn gate
  "LOUD tier gate. Returns the certified patch when its certificate discharges
   `required-tier`; otherwise an error naming the shortfall. NEVER silently
   applies a refactor whose witness falls short of what was asked for.

   In order:
   - :refuted is ALWAYS refused, whatever was required — refutation is evidence
     AGAINST the patch, not merely absent evidence.
   - :needs-review is ALWAYS refused — it is an explicit human gate, and a gate
     that can be bypassed by asking for nothing is not a gate.
   - required-tier :none demands no positive witness (the ungated default, so an
     uncertified recipe keeps working exactly as before).
   - any higher tier demands a :proven verdict at or above it."
  [{:keys [certificate] :as certified} required-tier]
  (let [{:keys [tier verdict]} certificate]
    (cond
      (= :refuted verdict)
      (r/err :certificate/refuted
             {:tier tier :verdict verdict :required required-tier
              :reason "evidence ran and contradicted the refactor"})

      (= :needs-review verdict)
      (r/err :certificate/needs-review
             {:tier tier :verdict verdict :required required-tier
              :reason "refactor is gated on human review and cannot auto-apply"})

      (= :none required-tier)
      (r/ok certified)

      (cert/discharged? certificate required-tier)
      (r/ok certified)

      :else
      (r/err :certificate/tier-downgrade
             {:tier      tier
              :verdict   verdict
              :required  required-tier
              :shortfall (- (long (cert/tier-rank required-tier))
                            (long (cert/tier-rank tier)))
              :reason    (str "refactor certified only at " tier
                              " (" verdict "), below the requested "
                              required-tier)}))))

(m/=> recipe-obligations [:=> [:cat :keyword] [:set :keyword]])
(m/=> certify-run [:=> [:cat :keyword :any :map] vschema/Certificate])
(m/=> gate [:=> [:cat CertifiedPatch vschema/Tier] :map])
