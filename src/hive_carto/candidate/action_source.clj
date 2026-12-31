;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.candidate.action-source
  "Deterministic source of proof-carrying AA transitions.

   Providers propose existing Action ADT values. This application service then
   resolves exact context, plans through AA, certifies the emitted patch with
   Carto's certificate producer, classifies behavioral evidence, and finally
   delegates strict admission to `candidate.certified-action`. Every refusal is
   retained in the report; no global registry and no caller-selected verb are
   required."
  (:require [clojure.string :as str]
            [hive-carto.artisan.action-algebra.action :as aa-action]
            [hive-carto.artisan.action-algebra.core :as aa]
            [hive-carto.artisan.action-algebra.verify :as behavior]
            [hive-carto.candidate.certified-action :as certified]
            [hive-carto.cartography.verify.certificate :as certificate]
            [hive-carto.cartography.verify.producer :as producer]
            [hive-contracts.candidate.world :as world]
            [hive-dsl.result :as r]
            [malli.core :as m]
            [hive-carto.candidate.observe :as observe] 
 [hive-carto.candidate.move :as move] 
 [hive-carto.candidate.meter :as meter]))

(def Rejection move/Rejection) 

 (def Truncations
  "Which of the three independent enumeration bounds cut the move set short.

   `:truncation/generation?` the provider stopped lowering findings;
   `:truncation/budget?` scored moves exceeded the certification budget;
   `:truncation/unpredicted?` moves whose delta abstained exceeded their own
   reserved budget."
  [:map {:closed true}
   [:truncation/generation? :boolean]
   [:truncation/budget? :boolean]
   [:truncation/unpredicted? :boolean]])

(def ProposedAction move/ProposedAction) 

 (def MoveBatch move/MoveBatch) 

 (def MoveEnumeration
  "Output of the free half of enumeration: which moves survived generation and
   the budgets, why the rest did not, the objective keys the ranking used, and
   the materialization reading taken across generation.

   `:moves/source-world` is the ALREADY-observed world the moves depart from,
   never a prediction. `:moves/objective-keys` empty means no move carried an
   estimate, so moves were ordered by provider and id alone."
  [:map {:closed true}
   [:moves/source-world world/WorldRef]
   [:moves/registry-hash world/Sha256]
   [:moves/objective-keys [:vector :keyword]]
   [:moves/selected [:vector move/CandidateMove]]
   [:moves/rejected [:vector move/Rejection]]
   [:moves/materializations meter/ZeroMaterializations]
   [:moves/truncations Truncations]
   [:moves/truncated? :boolean]])

(def EnumerationReport
  [:map {:closed true}
   [:enumeration/source-world world/WorldRef]
   [:enumeration/required-tier :keyword]
   [:enumeration/registry-hash world/Sha256]
   [:enumeration/objective-keys [:vector :keyword]]
   [:enumeration/moves [:vector move/CandidateMove]]
   [:enumeration/accepted [:vector certified/CertifiedAction]]
   [:enumeration/rejected [:vector move/Rejection]]
   [:enumeration/moves-materializations meter/ZeroMaterializations]
   [:enumeration/certified-materializations meter/MeterReading]
   [:enumeration/truncations Truncations]
   [:enumeration/truncated? :boolean]])

(def ^:private batch-valid? (m/validator move/MoveBatch)) 

 (def ^:private moves-valid? (m/validator MoveEnumeration))
(def ^:private report-valid? (m/validator EnumerationReport))

(defprotocol IActionProvider
  "Finite move source. Implementations return Result<MoveBatch>."
  (provider-id [provider])
  (propose-moves [provider source-world]))

(defprotocol IActionContextResolver
  "Resolve immutable territory facts required by AA for one proposal."
  (resolve-action-context [resolver source-world proposal]))

(defprotocol IPatchEvidenceSource
  "Return Result<evidence-map> for one leaf of an AA-produced patch."
  (evidence-for-leaf [source request leaf-patch]))

(defprotocol IBehaviorVerifier
  "Run the behavioral oracle for one planned transition.

   The return value is the oracle's Result, or nil when it did not run. AA's
   classifier turns nil/incompletion into an explicit abstention."
  (verify-transition [verifier request])) 

 (defprotocol IMovePredictor
  "Predicted objective delta for one world-free action. Never observes.

   An err return is a refusal that filters the action before the budget; an ok
   return whose components abstain is a legal but unscorable move.
   Implementations return Result<PredictedDelta>."
  (predictor-id [predictor])
  (predict-delta [predictor action])) 

 (defprotocol ITargetWorldSource
  "Observed target world for a planned patch.

   The world is OBSERVED, never predicted. A patch that cannot be observed has
   no target world and says so. Implementations return Result<WorldRef>."
  (observed-target [source request patch]))

(defrecord FnActionProvider [id propose-fn]
  IActionProvider
  (provider-id [_] id)
  (propose-moves [_ source-world]
    (propose-fn source-world)))

(defrecord FnActionContextResolver [resolve-fn]
  IActionContextResolver
  (resolve-action-context [_ source-world proposal]
    (resolve-fn source-world proposal)))

(defrecord FnPatchEvidenceSource [evidence-fn]
  IPatchEvidenceSource
  (evidence-for-leaf [_ request leaf-patch]
    (evidence-fn request leaf-patch)))

(defrecord FnBehaviorVerifier [verify-fn]
  IBehaviorVerifier
  (verify-transition [_ request]
    (verify-fn request))) 

 (defrecord FnMovePredictor [id predict-fn]
  IMovePredictor
  (predictor-id [_] id)
  (predict-delta [_ action]
    (predict-fn action))) 

 (defn fn-move-predictor
  ([f] (fn-move-predictor "fn-predictor" f))
  ([id f]
   (if (ifn? f)
     (r/ok (->FnMovePredictor id f))
     (r/err :action-source/invalid-predictor-function {:value f})))) 

 (defrecord FnTargetWorldSource [target-fn]
  ITargetWorldSource
  (observed-target [_ request patch]
    (target-fn request patch))) 

 (defn fn-target-world-source
  [f]
  (if (ifn? f)
    (r/ok (->FnTargetWorldSource f))
    (r/err :action-source/invalid-target-world-source {:value f})))

(defrecord ActionProviderRegistry [providers]) 

 (defn registry?
  "True when x is an action-provider registry."
  [x]
  (instance? ActionProviderRegistry x))

(defn- result?
  [value]
  (or (r/ok? value) (r/err? value)))

(defn- invoke-result
  [category f]
  (try
    (let [returned (f)]
      (if (result? returned)
        returned
        (r/err category {:returned returned})))
    (catch Throwable t
      (r/err category
             {:exception-class (.getName (class t))
              :message (.getMessage t)}))))

(defn- rejection
  ([stage error detail]
   (rejection stage error nil nil detail))
  ([stage error provider move-id detail]
   (cond-> {:rejection/stage stage
            :rejection/error error}
     (some? provider) (assoc :rejection/provider provider)
     (some? move-id) (assoc :rejection/move-id move-id)
     (some? detail) (assoc :rejection/detail detail)))) 

 (def default-max-generated
  "How many findings one provider lowers and scores when no cap is supplied.

   Bounds the planner sweep a provider performs; independent of the
   certification budget."
  128) 

 (def generation-truncation-errors
  "Rejection errors that mean move GENERATION was cut short rather than a
   generated move being refused. Extend by registration."
  #{:action-source/finding-generation-exhausted}) 

 (defn move-estimated?
  "True when `move` carries an `:estimated` component for EVERY key in
   `objective-keys`.

   False means the move is INCOMPARABLE on those keys, not that it is worse."
  [objective-keys move]
  (let [metrics (get-in move [:move/delta :delta/metrics])]
    (boolean
     (and (map? metrics)
          (every? (fn [k]
                    (= :estimated (:predicted/status (get metrics k))))
                  objective-keys))))) 

 (defn effective-objective-keys
  "Keys the move ranking uses: `objective-keys` when supplied, otherwise every
   metric any move ESTIMATED, in keyword order.

   Empty means no move carried an estimate, so ranking has no basis and moves
   are ordered by provider and id alone."
  [objective-keys moves]
  (if (seq objective-keys)
    (vec objective-keys)
    (vec (into (sorted-set)
               (comp (keep #(get-in % [:move/delta :delta/metrics]))
                     (mapcat identity)
                     (keep (fn [[k envelope]]
                             (when (= :estimated (:predicted/status envelope))
                               k))))
               moves))))

(defn- qn-action
  [variant finding]
  (let [qn (:finding/qn finding)]
    (if (and (string? qn) (not (str/blank? qn)))
      (r/ok (aa-action/action variant {:qn qn}))
      (r/err :action-source/missing-finding-field
             {:field :finding/qn :finding finding}))))

(defn- move-action
  [finding]
  (let [qn (:finding/qn finding)
        to-file (:finding/to-file finding)]
    (if (and (string? qn) (not (str/blank? qn))
             (string? to-file) (not (str/blank? to-file)))
      (r/ok (aa-action/action :action/move-form
                              {:qn qn :to-file to-file}))
      (r/err :action-source/missing-finding-field
             {:fields [:finding/qn :finding/to-file]
              :finding finding}))))

(defn- hoist-action
  [finding]
  (let [qn (:finding/qn finding)
        effects (:finding/effects finding)
        boundary (:finding/boundary-ns finding)]
    (if (and (string? qn) (not (str/blank? qn))
             (set? effects)
             (string? boundary) (not (str/blank? boundary)))
      (r/ok (aa-action/action :action/extract-effect-to-boundary
                              {:qn qn
                               :effects effects
                               :boundary-ns boundary}))
      (r/err :action-source/missing-finding-field
             {:fields [:finding/qn :finding/effects :finding/boundary-ns]
              :finding finding}))))

(def default-finding-rules
  "Small built-in adapter from normalized Carto findings to the closed AA ADT.

   Additional detector vocabularies extend by supplying another immutable rule
   map to `FindingActionProvider`; the Action algebra itself stays closed."
  {:purity/impure #(qn-action :action/make-pure %)
   :railway/let-ok #(qn-action :action/let-ok->fsm-pipeline %)
   :architecture/move #'move-action
   :effects/hoist #'hoist-action})

(defn finding->action
  "Translate one normalized finding through an immutable rule map."
  ([finding]
   (finding->action default-finding-rules finding))
  ([rules finding]
   (if-let [rule (get rules (:finding/kind finding))]
     (invoke-result :action-source/non-result-rule #(rule finding))
     (r/err :action-source/unsupported-finding
            {:kind (:finding/kind finding)
             :finding finding}))))

(defn finding-provider-batch
  "Turn findings into a deterministic MoveBatch, preserving all refusals.

   Observes nothing: each finding is lowered to an action and scored by
   `predictor`. Findings beyond `max-generated` are never lowered and never
   scored, and are reported as `:action-source/finding-generation-exhausted`;
   any step erring becomes a typed rejection rather than a silent drop."
  ([provider findings rules predictor source-world]
   (finding-provider-batch provider findings rules predictor
                           default-max-generated source-world))
  ([provider findings rules predictor max-generated _source-world]
   (let [cap (if (pos-int? max-generated) max-generated default-max-generated)
         sorted (sort-by world/sha256 findings)
         generated (take cap sorted)
         ungenerated (drop cap sorted)]
     (loop [remaining (seq generated)
            moves []
            rejected
            (mapv (fn [finding]
                    (rejection
                     :provider
                     :action-source/finding-generation-exhausted
                     provider nil
                     {:max-generated cap :finding finding}))
                  ungenerated)]
       (if-let [finding (first remaining)]
         (let [action-result (finding->action rules finding)]
           (if (r/err? action-result)
             (recur (next remaining)
                    moves
                    (conj rejected
                          (rejection :provider
                                     (:error action-result)
                                     provider nil action-result)))
             (let [action (:ok action-result)
                   delta-result
                   (invoke-result :action-source/non-result-predicted-delta
                                  #(predict-delta predictor action))]
               (if (r/err? delta-result)
                 (recur (next remaining)
                        moves
                        (conj rejected
                              (rejection :provider
                                         (:error delta-result)
                                         provider nil delta-result)))
                 (let [move-result
                       (move/make-move provider action
                                       (:ok delta-result) finding)]
                   (if (r/err? move-result)
                     (recur (next remaining)
                            moves
                            (conj rejected
                                  (rejection :provider
                                             (:error move-result)
                                             provider nil move-result)))
                     (recur (next remaining)
                            (conj moves (:ok move-result))
                            rejected)))))))
         (r/ok {:batch/moves (vec (sort-by :move/id moves))
                :batch/rejected (vec rejected)}))))))

(defrecord FindingActionProvider [id findings rules predictor max-generated]
  IActionProvider
  (provider-id [_] id)
  (propose-moves [_ source-world]
    (finding-provider-batch id findings rules predictor max-generated
                            source-world)))

(defn finding-action-provider
  "Create the built-in Carto-finding adapter.

   `predictor` is an IMovePredictor; `max-generated` bounds how many findings
   are lowered and scored."
  ([id findings predictor]
   (finding-action-provider id findings default-finding-rules predictor))
  ([id findings rules predictor]
   (finding-action-provider id findings rules predictor default-max-generated))
  ([id findings rules predictor max-generated]
   (->FindingActionProvider id (vec findings) rules predictor max-generated)))

(defn provider-registry
  "Build an immutable, lexically ordered provider registry.

   Duplicate or blank ids are configuration errors, never last-write-wins."
  [providers]
  (if-not (sequential? providers)
    (r/err :action-source/invalid-providers {:providers providers})
    (loop [remaining (seq providers)
           indexed (sorted-map)]
      (if-let [provider (first remaining)]
        (if-not (satisfies? IActionProvider provider)
          (r/err :action-source/invalid-provider {:provider provider})
          (let [id-result
                (try
                  (r/ok (provider-id provider))
                  (catch Throwable t
                    (r/err :action-source/provider-id-threw
                           {:exception-class (.getName (class t))
                            :message (.getMessage t)})))
                id (:ok id-result)]
            (cond
              (r/err? id-result) id-result
              (or (not (string? id)) (str/blank? id))
              (r/err :action-source/invalid-provider-id {:provider-id id})
              (contains? indexed id)
              (r/err :action-source/duplicate-provider-id {:provider-id id})
              :else
              (recur (next remaining) (assoc indexed id provider)))))
        (r/ok (->ActionProviderRegistry indexed))))))

(defn- patch-leaves
  [patch]
  (case (:adt/variant patch)
    :patch/empty []
    :patch/concat (mapcat patch-leaves (:patches patch))
    [patch]))

(defn- certify-plan
  [evidence-source request patch]
  (loop [remaining (seq (patch-leaves patch))
         evidence-by-digest {}]
    (if-let [leaf (first remaining)]
      (let [evidence-result
            (invoke-result
             :action-source/non-result-evidence
             #(evidence-for-leaf evidence-source request leaf))]
        (if (r/err? evidence-result)
          evidence-result
          (recur (next remaining)
                 (assoc evidence-by-digest
                        (world/sha256 leaf)
                        (:ok evidence-result)))))
      (try
        (r/ok
         (producer/certify-patch
          patch
          #(get evidence-by-digest (world/sha256 %))))
        (catch Throwable t
          (r/err :action-source/certificate-production-failed
                 {:exception-class (.getName (class t))
                  :message (.getMessage t)}))))))

(defn- rejected-result
  [stage provider move result]
  {:rejected
   (rejection stage
              (or (:error result) :action-source/unknown-rejection)
              provider (:move/id move) result)}) 

 (defn- collect-move-batches
  [registry source-world]
  (reduce-kv
   (fn [{:keys [moves rejected] :as acc} id provider]
     (let [batch-result
           (invoke-result
            :action-source/non-result-provider
            #(propose-moves provider source-world))]
       (cond
         (r/err? batch-result)
         (update acc :rejected conj
                 (rejection :provider (:error batch-result)
                            id nil batch-result))

         (not (batch-valid? (:ok batch-result)))
         (update acc :rejected conj
                 (rejection :provider :action-source/invalid-move-batch
                            id nil
                            {:batch (:ok batch-result)
                             :explain (m/explain move/MoveBatch
                                                 (:ok batch-result))}))

         :else
         (let [batch (:ok batch-result)
               [owned foreign]
               ((juxt #(filterv (fn [mv] (= id (:move/provider mv))) %)
                      #(filterv (fn [mv] (not= id (:move/provider mv))) %))
                (:batch/moves batch))]
           {:moves (into moves owned)
            :rejected
            (into rejected
                  (concat
                   (:batch/rejected batch)
                   (map (fn [mv]
                          (rejection :provider
                                     :action-source/provider-id-mismatch
                                     id (:move/id mv) mv))
                        foreign)))}))))
   {:moves [] :rejected []}
   (:providers registry))) 

 (defn- bound-moves
  [moves max-moves max-unpredicted objective-keys]
  (let [keys* (effective-objective-keys objective-keys moves)
        comparable? (fn [mv]
                      (or (empty? keys*) (move-estimated? keys* mv)))
        ordered (if (seq keys*)
                  (into (vec (move/rank-moves keys* (filterv comparable? moves)))
                        (sort-by (juxt :move/provider :move/id)
                                 (remove comparable? moves)))
                  (vec (sort-by (juxt :move/provider :move/id) moves)))
        [unique duplicates]
        (reduce
         (fn [[kept rejected] mv]
           (if (some #(= (:move/id mv) (:move/id %)) kept)
             [kept (conj rejected mv)]
             [(conj kept mv) rejected]))
         [[] []]
         ordered)
        comparable (filterv comparable? unique)
        incomparable (into [] (remove comparable?) unique)
        ranked-selected (vec (take max-moves comparable))
        ranked-overflow (vec (drop max-moves comparable))
        reserved-selected (vec (take max-unpredicted incomparable))
        reserved-overflow (vec (drop max-unpredicted incomparable))
        duplicate-rejections
        (mapv (fn [mv]
                (rejection :budget :action-source/duplicate-move
                           (:move/provider mv)
                           (:move/id mv) mv))
              duplicates)
        overflow-rejections
        (mapv (fn [mv]
                (rejection :budget :action-source/move-budget-exhausted
                           (:move/provider mv)
                           (:move/id mv)
                           {:max-moves max-moves
                            :objective-keys keys*}))
              ranked-overflow)
        unpredicted-rejections
        (mapv (fn [mv]
                (rejection :budget :action-source/unpredictable-move-budget
                           (:move/provider mv)
                           (:move/id mv)
                           {:max-unpredicted-moves max-unpredicted
                            :objective-keys keys*
                            :reason :prediction-abstained}))
              reserved-overflow)]
    {:objective-keys keys*
     :selected (into ranked-selected reserved-selected)
     :rejected (into duplicate-rejections
                     (into overflow-rejections unpredicted-rejections))
     :budget-truncated? (boolean (seq ranked-overflow))
     :unpredicted-truncated? (boolean (seq reserved-overflow))})) 

 (defn enumerate-moves
  "Enumerate and budget the candidate moves departing from `source-world`.

   Materializes nothing: the reported reading is the meter's own count across
   generation, and a measured non-zero count is a refusal rather than a
   surprise. Both budgets run here, before any observation, so a truncated move
   never pays for a materialization it cannot use.

   A move whose predicted delta abstains is INCOMPARABLE: it is never dropped
   in favour of a scored move, only by `:max-unpredicted-moves`, and that
   refusal is reported separately from `:max-moves`."
  [{:keys [registry source-world objective-keys max-moves max-unpredicted-moves
           materialization-meter]
    :or {max-moves 128 objective-keys []}}]
  (let [source-check (world/verify-world source-world)
        unpredicted-budget (or max-unpredicted-moves max-moves)]
    (cond
      (not (instance? ActionProviderRegistry registry))
      (r/err :action-source/invalid-registry {:registry registry})

      (r/err? source-check)
      (r/err :action-source/invalid-source-world {:cause source-check})

      (not (pos-int? max-moves))
      (r/err :action-source/invalid-budget {:max-moves max-moves})

      (not (pos-int? unpredicted-budget))
      (r/err :action-source/invalid-budget
             {:max-unpredicted-moves unpredicted-budget})

      :else
      (let [before (meter/reading materialization-meter)
            {raw-moves :moves provider-rejected :rejected}
            (collect-move-batches registry source-world)
            {moves :selected
             budget-rejected :rejected
             effective-keys :objective-keys
             budget-truncated? :budget-truncated?
             unpredicted-truncated? :unpredicted-truncated?}
            (bound-moves raw-moves max-moves unpredicted-budget objective-keys)
            after (meter/reading materialization-meter)
            materializations (meter/delta before after)
            truncations
            {:truncation/generation?
             (boolean (some #(contains? generation-truncation-errors
                                        (:rejection/error %))
                            provider-rejected))
             :truncation/budget? budget-truncated?
             :truncation/unpredicted? unpredicted-truncated?}
            report
            {:moves/source-world source-world
             :moves/registry-hash
             (world/sha256
              [(vec (keys (:providers registry)))
               (mapv :move/id moves)
               (:world/hash source-world)
               effective-keys
               max-moves
               unpredicted-budget
               truncations])
             :moves/objective-keys effective-keys
             :moves/selected moves
             :moves/rejected
             (vec (concat provider-rejected budget-rejected))
             :moves/materializations materializations
             :moves/truncations truncations
             :moves/truncated? (boolean (some true? (vals truncations)))}]
        (cond
          (and (= :measured (:meter/status materializations))
               (pos? (:meter/value materializations)))
          (r/err :action-source/enumeration-materialized
                 {:materializations materializations})

          (not (moves-valid? report))
          (r/err :action-source/invalid-move-enumeration
                 {:report report
                  :explain (m/explain MoveEnumeration report)})

          :else (r/ok report)))))) 

 (defn certify-move
  "Certify one move into a proof-carrying edge, or refuse it with a typed
   rejection.

   The target world is OBSERVED through `target-world-source`; the request this
   builds carries no target world, so no port can be handed one."
  [context-resolver evidence-source behavior-verifier target-world-source
   source-world required-tier move]
  (let [provider (:move/provider move)
        ctx-result
        (invoke-result
         :action-source/non-result-context
         #(resolve-action-context context-resolver source-world move))]
    (if (r/err? ctx-result)
      (rejected-result :context provider move ctx-result)
      (let [plan-result
            (invoke-result
             :action-source/non-result-plan
             #(aa/plan (:move/action move) (:ok ctx-result)))]
        (if (r/err? plan-result)
          (rejected-result :plan provider move plan-result)
          (let [verdict (:ok plan-result)
                patch (:patch verdict)
                request {:request/source-world source-world
                         :request/move move
                         :request/plan verdict}
                certificate-result
                (if patch
                  (certify-plan evidence-source request patch)
                  (r/ok nil))]
            (if (r/err? certificate-result)
              (rejected-result :certificate provider move certificate-result)
              (let [target-result
                    (invoke-result
                     :action-source/non-result-target-world
                     #(observed-target target-world-source request patch))]
                (if (r/err? target-result)
                  (rejected-result :target provider move target-result)
                  (let [behavior-result
                        (try
                          (r/ok (verify-transition behavior-verifier request))
                          (catch Throwable t
                            (r/err :action-source/behavior-verifier-threw
                                   {:exception-class (.getName (class t))
                                    :message (.getMessage t)})))]
                    (if (r/err? behavior-result)
                      (rejected-result :behavior provider move behavior-result)
                      (let [behavior-verdict
                            (behavior/classify (:move/action move)
                                               (:ok behavior-result))
                            ;; The oracle samples FROM the anchors' declared
                            ;; contracts, so the weakest evidence kind among
                            ;; them caps what this transition may discharge.
                            evidence-provenance
                            (when patch
                              (r/rescue nil
                                (observe/sampled-provenance
                                 (vec (observe/patch-anchor-qns patch)))))
                            admitted
                            (certified/admit
                             {:plan-result plan-result
                              :certificate (:ok certificate-result)
                              :behavior behavior-verdict
                              :required-tier required-tier
                              :source-world source-world
                              :target-world (:ok target-result)
                              :evidence-provenance evidence-provenance})]
                        (if (r/ok? admitted)
                          {:accepted (:ok admitted)}
                          (rejected-result :admission provider move
                                           admitted)))))))))))))) 

 (defn certify-moves
  "Certify every move: the admitted edges, the typed rejections, and the
   materialization reading taken across the certification pass."
  [{:keys [moves context-resolver evidence-source behavior-verifier
           target-world-source source-world required-tier
           materialization-meter]}]
  (let [before (meter/reading materialization-meter)
        outcomes (mapv #(certify-move context-resolver evidence-source
                                      behavior-verifier target-world-source
                                      source-world required-tier %)
                       moves)
        after (meter/reading materialization-meter)]
    {:accepted (into [] (keep :accepted) outcomes)
     :rejected (into [] (keep :rejected) outcomes)
     :materializations (meter/delta before after)}))

(defn enumerate-applicable
  "Enumerate the candidate moves, then strictly admit every one of them.

   Enumeration materializes nothing and is bounded before any observation;
   certification observes exactly the moves that survived the budgets. Fatal
   configuration/world errors return Result err. Individual provider, context,
   law, certificate, target and behavior failures stay in the successful report
   as typed rejections so search remains inspectable and deterministic."
  [{:keys [registry source-world context-resolver evidence-source
           behavior-verifier target-world-source required-tier max-proposals
           max-unpredicted-moves objective-keys materialization-meter]
    :or {required-tier :structural max-proposals 128 objective-keys []}}]
  (cond
    (not (satisfies? IActionContextResolver context-resolver))
    (r/err :action-source/invalid-context-resolver
           {:resolver context-resolver})

    (not (satisfies? IPatchEvidenceSource evidence-source))
    (r/err :action-source/invalid-evidence-source
           {:source evidence-source})

    (not (satisfies? IBehaviorVerifier behavior-verifier))
    (r/err :action-source/invalid-behavior-verifier
           {:verifier behavior-verifier})

    (not (satisfies? ITargetWorldSource target-world-source))
    (r/err :action-source/invalid-target-world-source
           {:source target-world-source})

    (not (contains? certificate/tier-rank required-tier))
    (r/err :action-source/invalid-required-tier
           {:required-tier required-tier})

    :else
    (r/let-ok [enumerated (enumerate-moves
                           {:registry registry
                            :source-world source-world
                            :objective-keys objective-keys
                            :max-moves max-proposals
                            :max-unpredicted-moves max-unpredicted-moves
                            :materialization-meter materialization-meter})]
      (let [moves (:moves/selected enumerated)
            certified (certify-moves
                       {:moves moves
                        :context-resolver context-resolver
                        :evidence-source evidence-source
                        :behavior-verifier behavior-verifier
                        :target-world-source target-world-source
                        :source-world source-world
                        :required-tier required-tier
                        :materialization-meter materialization-meter})
            report
            {:enumeration/source-world source-world
             :enumeration/required-tier required-tier
             :enumeration/registry-hash
             (world/sha256 [(:moves/registry-hash enumerated) required-tier])
             :enumeration/objective-keys (:moves/objective-keys enumerated)
             :enumeration/moves moves
             :enumeration/accepted (:accepted certified)
             :enumeration/rejected
             (into (vec (:moves/rejected enumerated)) (:rejected certified))
             :enumeration/moves-materializations
             (:moves/materializations enumerated)
             :enumeration/certified-materializations
             (:materializations certified)
             :enumeration/truncations (:moves/truncations enumerated)
             :enumeration/truncated? (:moves/truncated? enumerated)}]
        (if (report-valid? report)
          (r/ok report)
          (r/err :action-source/invalid-report
                 {:report report
                  :explain (m/explain EnumerationReport report)}))))))
