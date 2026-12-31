(ns hive-carto.candidate.preview
  "Preview-only namespace-partition orchestration."
  (:require [hive-carto.candidate.action-source :as action-source]
            [hive-carto.candidate.hydration :as hydration]
            [hive-carto.candidate.objective :as objective]
            [hive-carto.candidate.pareto :as pareto]
            [hive-carto.candidate.partition :as partition]
            [hive-carto.candidate.path-witness :as path-tier]
            [hive-carto.candidate.seal :as seal]
            [hive-contracts.candidate.world :as world]
            [hive-dsl.result :as r]
            [malli.core :as m]))

(def PreviewGoal
  [:map {:closed true}
   [:preview/world world/WorldRef]
   [:preview/hit :map]
   [:preview/graph objective/Graph]
   [:preview/baseline objective/Assignment]])

(def PreviewConfig
  [:map {:closed true}
   [:preview/partition-options {:optional true} :map]
   [:preview/objective-options {:optional true} :map]
   [:preview/objective-keys {:optional true} [:vector :keyword]]
   [:preview/evidence {:optional true} :map]
   [:preview/search-options {:optional true} :map]
   [:preview/selected-candidate-id {:optional true} world/Sha256]
   [:preview/required-tier {:optional true} :keyword]
   [:preview/max-proposals {:optional true} pos-int?]
   [:preview/max-unpredicted-moves {:optional true} pos-int?]
   [:preview/min-candidates
    {:optional true}
    [:and pos-int? [:fn (fn [n] (<= 3 n))]]]])

(def default-config
  {:preview/partition-options {}
   :preview/objective-options {}
   :preview/evidence {}
   :preview/search-options {}
   :preview/required-tier :structural
   :preview/max-proposals 128
   :preview/min-candidates 3})

(def PathProjection
  [:map {:closed true}
   [:path-projection/initial
    [:vector {:min 1} pareto/CandidatePath]]
   [:path-projection/expand [:fn ifn?]]])

(def PreviewVerification
  [:map {:closed true}
   [:verification/reprojection seal/ReprojectionReceipt]
   [:verification/evidence [:vector {:min 1} seal/VerificationEvidence]]
   [:verification/actual world/ObjectiveVector]
   [:verification/path-status [:enum :verified :refuted :abstain]]
   [:verification/goal-status [:enum :verified :refuted :abstain]]
   [:verification/detail {:optional true} :any]])

(def PathWitness
  "Witness for the selected path.

   The first four keys are the identity `seal/PathWitness` binds; the last two
   are the certificate composition the preview gates on BEFORE a seal exists.
   `:path/composed-tier` is the FLOOR over `:path/edge-tiers`, so it reads
   `:unknown` for an empty chain or a chain carrying an undischarged edge."
  [:map {:closed true}
   [:path/source-world-hash world/Sha256]
   [:path/target-world-hash world/Sha256]
   [:path/edge-ids [:vector world/Sha256]]
   [:path/status [:enum :verified :refuted :abstain]]
   [:path/composed-tier path-tier/ComposedTier]
   [:path/edge-tiers [:vector path-tier/ComposedTier]]])

(def PreviewReport
  [:map {:closed true}
   [:preview/version [:= 1]]
   [:preview/mode [:= :preview-only]]
   [:preview/auto-merge? [:= false]]
   [:preview/production-moves-gated? [:= true]]
   [:preview/goal-hash world/Sha256]
   [:preview/config-hash world/Sha256]
   [:preview/hydrated hydration/HydratedForm]
   [:preview/enumeration action-source/EnumerationReport]
   [:preview/partition :map]
   [:preview/evaluations [:vector :any]]
   [:preview/search pareto/PathSearchReport]
   [:preview/candidates [:vector {:min 3} world/Candidate]]
   [:preview/selected world/Candidate]
   [:preview/selected-path pareto/CandidatePath]
   [:preview/verification PreviewVerification]
   [:preview/path-witness PathWitness]
   [:preview/seal seal/CandidateSeal]
   [:preview/before-objectives world/ObjectiveVector]
   [:preview/after-objectives world/ObjectiveVector]
   [:preview/ordered-certificates [:vector {:min 1} :any]]
   [:preview/reversible? :boolean]
   [:preview/migration-cost number?]
   [:preview/assurance world/Assurance]
   [:preview/rejections [:vector :any]]])

(defprotocol IPreviewPathProjector
  (project-paths
    [projector context]
    "Return Result<PathProjection> from inert split-recipe previews.
     Initial paths bind :path/value {:preview/partition-id id}, preserve
     predicted objective scalars, and use target-bound metric sources.
     Implementations may not persist, merge, or commit production changes."))

(defprotocol IPreviewVerifier
  (verify-path
    [verifier context]
    "Read-only verification of one disposable materialized preview overlay."))

(defrecord FnPreviewPathProjector [project-fn]
  IPreviewPathProjector
  (project-paths [_ context]
    (project-fn context)))

(defrecord FnPreviewVerifier [verify-fn]
  IPreviewVerifier
  (verify-path [_ context]
    (verify-fn context)))

(defn fn-preview-path-projector
  [f]
  (if (ifn? f)
    (r/ok (->FnPreviewPathProjector f))
    (r/err :preview/invalid-projector-function {:value f})))

(defn fn-preview-verifier
  [f]
  (if (ifn? f)
    (r/ok (->FnPreviewVerifier f))
    (r/err :preview/invalid-verifier-function {:value f})))

(defprotocol IPreviewPartitionGenerator
  (generate-partitions
    [generator context]
    "Return Result<partition report>. Production adapters must preserve preview-only split semantics."))

(defrecord FnPreviewPartitionGenerator [generate-fn]
  IPreviewPartitionGenerator
  (generate-partitions [_ context]
    (generate-fn context)))

(defn fn-preview-partition-generator
  [f]
  (if (ifn? f)
    (r/ok (->FnPreviewPartitionGenerator f))
    (r/err :preview/invalid-partition-generator-function {:value f})))

(defn- result-stage
  [stage thunk]
  (try
    (let [result (thunk)]
      (cond
        (r/ok? result) result
        (r/err? result)
        (r/err (keyword "preview" (str (name stage) "-failed"))
               {:stage stage :cause result})
        :else
        (r/err :preview/non-result
               {:stage stage :returned result})))
    (catch Throwable t
      (r/err :preview/stage-threw
             {:stage stage
              :exception-class (.getName (class t))
              :message (.getMessage t)}))))

(defn- ports-error
  [ports]
  (cond
    (not (map? ports))
    (r/err :preview/invalid-ports {:ports ports})

    (not (satisfies? hydration/IExactSourceStore
                     (:source-store ports)))
    (r/err :preview/invalid-source-store)

    (not (action-source/registry? (:action-registry ports)))
    (r/err :preview/invalid-action-registry)

    (not (satisfies? action-source/IActionContextResolver
                     (:context-resolver ports)))
    (r/err :preview/invalid-context-resolver)

    (not (satisfies? action-source/IPatchEvidenceSource
                     (:patch-evidence-source ports)))
    (r/err :preview/invalid-patch-evidence-source)

    (not (satisfies? action-source/IBehaviorVerifier
                     (:behavior-verifier ports)))
    (r/err :preview/invalid-behavior-verifier)

    (not (satisfies? action-source/ITargetWorldSource
                     (:target-world-source ports)))
    (r/err :preview/invalid-target-world-source)

    (not (satisfies? IPreviewPathProjector
                     (:path-projector ports)))
    (r/err :preview/invalid-path-projector)

    (not (satisfies? IPreviewVerifier
                     (:preview-verifier ports)))
    (r/err :preview/invalid-preview-verifier)

    (and (contains? ports :partition-generator)
         (not (satisfies? IPreviewPartitionGenerator
                          (:partition-generator ports))))
    (r/err :preview/invalid-partition-generator)

    :else nil))

(defn- layout-evidence-fn
  "layout -> the evidence that layout is scored against. An `:evidence-fn` PORT
   lets a layout's own partition determine its evidence; with none wired, every
   layout is scored against the one shared `:preview/evidence` map. A provider
   that throws or returns a non-map falls back to the shared evidence rather
   than scoring a layout against nothing."
  [ports config]
  (let [shared (:preview/evidence config)
        provider (:evidence-fn ports)]
    (if (ifn? provider)
      (fn [layout]
        (let [evidence (r/rescue nil (provider layout))]
          (if (map? evidence) evidence shared)))
      (constantly shared))))

(defn- evaluate-layouts
  "Objective evaluation of every layout in `candidates`.

   `evidence-fn` maps a layout to the evidence THAT layout is scored against,
   so a layout's own partition determines its evidence instead of every layout
   sharing one envelope. `declared-evidence` is the envelope the caller
   declared `:evidence-hash` for: a layout scored against exactly that keeps
   the caller's binding intact, and a layout scored against evidence the caller
   never saw is bound to the hash of what was actually scored."
  [world-ref graph baseline candidates config declared-evidence evidence-fn]
  (loop [remaining candidates
         evaluated []]
    (if-let [layout (first remaining)]
      (let [evidence (evidence-fn layout)
            layout-config
            (cond-> (assoc config :baseline-assignment baseline)
              (not= declared-evidence evidence)
              (assoc :evidence-hash (world/sha256 evidence)))
            result
            (objective/evaluate
             world-ref graph (:partition/layout layout)
             layout-config
             evidence)]
        (if (r/err? result)
          (r/err :preview/objective-failed
                 {:partition-id (:partition/id layout)
                  :cause result})
          (recur (next remaining)
                 (conj evaluated
                       {:preview/layout layout
                        :preview/evaluation (:ok result)}))))
      (r/ok evaluated))))

(defn- invoke-partition
  [ports goal config]
  (result-stage
   :partition
   #(if-let [generator (:partition-generator ports)]
      (generate-partitions
       generator
       {:preview/world (:preview/world goal)
        :preview/graph (:preview/graph goal)
        :preview/baseline (:preview/baseline goal)
        :preview/options (:preview/partition-options config)})
      (partition/generate
       (:preview/graph goal)
       (:preview/baseline goal)
       (:preview/partition-options config)))))

(defn- objective-signature
  [objectives]
  (into (sorted-map)
        (map (fn [[metric envelope]]
               [metric
                (select-keys envelope
                             [:metric/status :metric/value :metric/reason])]))
        objectives))

(defn- projection-binding-error
  [source-world accepted-by-id evaluated-by-id path]
  (let [partition-id (get-in path [:path/value :preview/partition-id])
        evaluated (get evaluated-by-id partition-id)
        layout (:preview/layout evaluated)
        expected-vector
        (get-in evaluated [:preview/evaluation :objective/vector])
        projection (:partition/projection layout)
        first-edge (first (:path/edges path))
        accepted-edge (get accepted-by-id (:edge/id first-edge))]
    (cond
      (not= (:world/hash source-world)
            (get-in path [:path/source :world/hash]))
      :preview/path-source-mismatch

      (nil? evaluated)
      :preview/path-partition-unbound

      (:partition/baseline? layout)
      :preview/baseline-is-not-a-transition

      (nil? projection)
      :preview/missing-partition-projection

      (not= true
            (get-in projection
                    [:projection/request :preview?]))
      :preview/non-preview-projection

      (empty? (:path/edges path))
      :preview/empty-transition-path

      (not= first-edge accepted-edge)
      :preview/first-edge-not-enumerated

      (not (partition/realizes? layout (:edge/action first-edge)))
      :preview/first-edge-not-in-layout

      (not= (:projection/migration-cost projection)
            (:path/migration-cost path))
      :preview/migration-cost-mismatch

      (not= (objective-signature expected-vector)
            (objective-signature (:path/objectives path)))
      :preview/predicted-objective-mismatch

      :else nil)))

(defn- validate-path-bindings
  [source-world enumeration evaluations paths]
  (let [accepted-by-id
        (into {} (map (juxt :edge/id identity))
              (:enumeration/accepted enumeration))
        evaluated-by-id
        (into {}
              (map (juxt #(get-in % [:preview/layout :partition/id])
                         identity))
              evaluations)]
    (if-let [[path error]
             (some (fn [path]
                     (when-let [error
                                (projection-binding-error
                                 source-world accepted-by-id
                                 evaluated-by-id path)]
                       [path error]))
                   paths)]
      (r/err error {:path-id (:path/id path)})
      (r/ok paths))))

(defn- invoke-projector
  [projector context]
  (let [result (result-stage :projection
                             #(project-paths projector context))]
    (cond
      (r/err? result) result
      (not (m/validate PathProjection (:ok result)))
      (r/err :preview/invalid-path-projection
             {:projection (:ok result)
              :explain (m/explain PathProjection (:ok result))})
      :else result)))

(defn- invoke-verifier
  [verifier context]
  (let [result (result-stage :verification
                             #(verify-path verifier context))]
    (cond
      (r/err? result) result
      (not (m/validate PreviewVerification (:ok result)))
      (r/err :preview/invalid-verification
             {:verification (:ok result)
              :explain (m/explain PreviewVerification (:ok result))})
      :else result)))

(defn- selected-path
  [paths selected-id]
  (if selected-id
    (some #(when (= selected-id (:path/id %)) %) paths)
    (first paths)))

(defn- verification-refusal
  [verification]
  (cond
    (= :refuted (:verification/path-status verification))
    :preview/path-refuted

    (= :abstain (:verification/path-status verification))
    :preview/path-abstained

    (= :refuted (:verification/goal-status verification))
    :preview/goal-refuted

    (= :abstain (:verification/goal-status verification))
    :preview/goal-abstained

    :else nil))

(defn- path-witness
  "The selected path's `PathWitness`: world/edge identity plus the composition
   of the chain's edge certificates. An edge that discharges nothing composes
   `:path/composed-tier` to `:unknown`, which meets no required tier."
  [path verification]
  (let [edges (:path/edges path)]
    {:path/source-world-hash (get-in path [:path/source :world/hash])
     :path/target-world-hash (get-in path [:path/target :world/hash])
     :path/edge-ids (mapv :edge/id edges)
     :path/status (:verification/path-status verification)
     :path/composed-tier (path-tier/compose-tier edges)
     :path/edge-tiers (path-tier/edge-tiers edges)}))

(defn- sealed-witness
  "The identity keys `seal/PathWitness` (a closed schema) admits.

   The composition keys are deliberately not sealed: `finish-preview` REFUSES a
   composition shortfall before a seal is ever constructed, so every seal that
   exists already belongs to a path whose floor met the required tier."
  [witness]
  (select-keys witness [:path/source-world-hash
                        :path/target-world-hash
                        :path/edge-ids
                        :path/status]))

(defn- transition-assurance
  [edges]
  (let [claims (map #(get-in % [:edge/assurance :transition]) edges)]
    (cond
      (some #{:refuted} claims) :refuted
      (and (seq claims) (every? #{:verified} claims)) :verified
      :else :unknown)))

(defn- independent-assurance
  "Assurance for the selected path.

   `:path` is raised to `:verified` only when the verifier says `:verified` AND
   `composed-tier` meets `required-tier`; a chain that composes below the bar
   claims `:unknown`. `finish-preview` refuses such a chain outright, so this
   floor is the second line, never the reporting of a silent downgrade."
  [path verification search composed-tier required-tier]
  {:transition (transition-assurance (:path/edges path))
   :path (case (:verification/path-status verification)
           :refuted :refuted
           :verified (if (path-tier/meets-tier? composed-tier required-tier)
                       :verified
                       :unknown)
           :unknown)
   :goal (case (:verification/goal-status verification)
           :verified :verified
           :refuted :refuted
           :unknown)
   :optimality (get-in search
                       [:path-search/assurance :optimality]
                       :unknown)})

(defn- conservative-assurance
  [path search]
  {:transition (transition-assurance (:path/edges path))
   :path :unknown
   :goal :unknown
   :optimality (get-in search
                       [:path-search/assurance :optimality]
                       :unknown)})

(defn- path->candidate
  [path assurance objectives]
  {:candidate/id (:path/id path)
   :candidate/world (:path/target path)
   :candidate/path (mapv :edge/id (:path/edges path))
   :candidate/objectives objectives
   :candidate/assurance assurance
   :candidate/migration-cost (:path/migration-cost path)})

(defn- finish-preview
  "Refuse, or build the `PreviewReport` for the selected path.

   Two independent gates run before a seal exists: the verifier's own verdict,
   and the certificate composition of the whole chain. A chain whose floor
   falls below `:preview/required-tier` is refused by name as
   `:preview/path-tier-composition-shortfall` — never sealed, and never
   downgraded into a quieter assurance."
  [goal config hydrated enumeration partition-result evaluations
   search selected verification]
  (let [required-tier (:preview/required-tier config)
        refusal (verification-refusal verification)
        witness (path-witness selected verification)
        shortfall (path-tier/composition-shortfall
                   (:path/edges selected) required-tier)]
    (cond
      refusal
      (r/err refusal
             {:path-id (:path/id selected)
              :verification verification})

      shortfall
      (r/err :preview/path-tier-composition-shortfall
             (assoc shortfall :path-id (:path/id selected)))

      :else
      (let [seal-result
            (seal/bind-verification
             (:path/target selected)
             (:verification/reprojection verification)
             (:verification/evidence verification)
             (:path/objectives selected)
             (:verification/actual verification)
             (sealed-witness witness))]
        (if (r/err? seal-result)
          (r/err :preview/seal-failed {:cause seal-result})
          (let [assurance (independent-assurance
                           selected verification search
                           (:path/composed-tier witness) required-tier)
                selected-candidate
                (path->candidate selected assurance
                                 (:verification/actual verification))
                candidates
                (mapv
                 (fn [path]
                   (if (= (:path/id selected) (:path/id path))
                     selected-candidate
                     (path->candidate
                      path (conservative-assurance path search)
                      (:path/objectives path))))
                 (:path-search/results search))
                report
                {:preview/version 1
                 :preview/mode :preview-only
                 :preview/auto-merge? false
                 :preview/production-moves-gated? true
                 :preview/goal-hash (world/sha256 goal)
                 :preview/config-hash (world/sha256 config)
                 :preview/hydrated hydrated
                 :preview/enumeration enumeration
                 :preview/partition partition-result
                 :preview/evaluations evaluations
                 :preview/search search
                 :preview/candidates candidates
                 :preview/selected selected-candidate
                 :preview/selected-path selected
                 :preview/verification verification
                 :preview/path-witness witness
                 :preview/seal (:ok seal-result)
                 :preview/before-objectives (:path/baseline selected)
                 :preview/after-objectives
                 (:verification/actual verification)
                 :preview/ordered-certificates
                 (mapv :edge/certificate (:path/edges selected))
                 :preview/reversible?
                 (boolean
                  (and (seq (:path/edges selected))
                       (every? :edge/reversible?
                               (:path/edges selected))))
                 :preview/migration-cost (:path/migration-cost selected)
                 :preview/assurance assurance
                 :preview/rejections
                 (vec
                  (concat (:enumeration/rejected enumeration)
                          (:path-search/rejected search)))}]
            (cond
              (< (count candidates) 3)
              (r/err :preview/insufficient-pareto-candidates
                     {:required 3 :actual (count candidates)})

              (not (every? world/candidate? candidates))
              (r/err :preview/invalid-candidate-set
                     {:candidates candidates})

              (not (m/validate PreviewReport report))
              (r/err :preview/invalid-report
                     {:report report
                      :explain (m/explain PreviewReport report)})

              :else (r/ok report))))))))

(defn preview
  "Run one deterministic preview-only namespace-partition command.
   The API accepts no production mutation capability."
  [ports goal supplied-config]
  (let [caller-config (when (map? supplied-config) supplied-config)
        config (if (map? supplied-config)
                 (merge default-config supplied-config)
                 supplied-config)
        port-error (ports-error ports)
        world-ref (:preview/world goal)
        world-check (when (map? goal) (world/verify-world world-ref))]
    (cond
      port-error port-error

      (not (m/validate PreviewGoal goal))
      (r/err :preview/invalid-goal
             {:goal goal :explain (m/explain PreviewGoal goal)})

      (r/err? world-check)
      (r/err :preview/stale-world {:cause world-check})

      (not (m/validate PreviewConfig config))
      (r/err :preview/invalid-config
             {:config config :explain (m/explain PreviewConfig config)})

      :else
      (loop [stage :hydrate
             state {:goal goal
                    :config config
                    :ports ports
                    :world world-ref}]
        (case stage
          :hydrate
          (let [result
                (result-stage
                 :hydration
                 #(hydration/hydrate-hit
                   (:source-store ports) world-ref (:preview/hit goal)))]
            (if (r/err? result)
              result
              (recur :enumerate (assoc state :hydrated (:ok result)))))

          :enumerate
          (let [result
                (result-stage
                 :enumeration
                 #(action-source/enumerate-applicable
                   {:registry (:action-registry ports)
                    :source-world world-ref
                    :context-resolver (:context-resolver ports)
                    :evidence-source (:patch-evidence-source ports)
                    :behavior-verifier (:behavior-verifier ports)
                    :target-world-source (:target-world-source ports)
                    :materialization-meter (:materialization-meter ports)
                    :objective-keys (or (:preview/objective-keys config)
                                        (:objective-keys ports)
                                        [])
                    :required-tier (:preview/required-tier config)
                    :max-unpredicted-moves
                    (or (:preview/max-unpredicted-moves config)
                        (:max-unpredicted-moves ports))
                    :max-proposals
                    (or (:preview/max-proposals caller-config)
                        (:max-moves ports)
                        (:preview/max-proposals config))}))]
            (cond
              (r/err? result) result
              (empty? (get-in result [:ok :enumeration/accepted]))
              (r/err :preview/no-certified-actions
                     {:enumeration (:ok result)})
              :else
              (recur :partition
                     (assoc state :enumeration (:ok result)))))

          :partition
          (let [result
                (invoke-partition (:ports state) goal config)]
            (if (r/err? result)
              result
              (recur :evaluate (assoc state :partition (:ok result)))))

          :evaluate
          (let [result
                (evaluate-layouts
                 world-ref (:preview/graph goal)
                 (:preview/baseline goal)
                 (get-in state [:partition :partition/candidates])
                 (:preview/objective-options config)
                 (:preview/evidence config)
                 (layout-evidence-fn ports config))]
            (if (r/err? result)
              result
              (recur :project (assoc state :evaluations (:ok result)))))

          :project
          (let [context
                {:preview/goal goal
                 :preview/config config
                 :preview/hydrated (:hydrated state)
                 :preview/enumeration (:enumeration state)
                 :preview/partition (:partition state)
                 :preview/evaluations (:evaluations state)}
                result
                (invoke-projector (:path-projector ports) context)]
            (if (r/err? result)
              result
              (let [projection (:ok result)
                    initial (:path-projection/initial projection)
                    checked
                    (validate-path-bindings
                     world-ref (:enumeration state)
                     (:evaluations state) initial)]
                (if (r/err? checked)
                  checked
                  (recur :search
                         (assoc state
                                :context context
                                :projection projection))))))

          :search
          (let [projection (:projection state)
                result
                (result-stage
                 :search
                 #(pareto/search-candidate-paths
                   (:path-projection/initial projection)
                   (:path-projection/expand projection)
                   (:preview/search-options config)))]
            (if (r/err? result)
              result
              (let [search (:ok result)
                    paths (:path-search/results search)
                    checked
                    (validate-path-bindings
                     world-ref (:enumeration state)
                     (:evaluations state) paths)]
                (cond
                  (r/err? checked) checked
                  (< (count paths) (:preview/min-candidates config))
                  (r/err :preview/insufficient-pareto-candidates
                         {:required (:preview/min-candidates config)
                          :actual (count paths)
                          :search search})
                  :else
                  (recur :select (assoc state :search search))))))

          :select
          (let [search (:search state)
                selected
                (selected-path
                 (:path-search/results search)
                 (:preview/selected-candidate-id config))]
            (if (nil? selected)
              (r/err :preview/selected-candidate-missing
                     {:selected-id
                      (:preview/selected-candidate-id config)})
              (recur :verify (assoc state :selected selected))))

          :verify
          (let [selected (:selected state)
                search (:search state)
                result
                (invoke-verifier
                 (:preview-verifier ports)
                 (assoc (:context state)
                        :preview/search search
                        :preview/selected-path selected))]
            (if (r/err? result)
              result
              (finish-preview
               goal config (:hydrated state) (:enumeration state)
               (:partition state) (:evaluations state)
               search selected (:ok result))))

          (r/err :preview/unknown-stage {:stage stage}))))))