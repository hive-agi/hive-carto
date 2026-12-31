(ns hive-carto.cartography.formulas.certify
  "Certificate assembly and gates for formula plans."
  (:require [clojure.set :as set]
            [hive-dsl.result :as r]
            [hive-carto.artisan.carto.kernel.patch :as patch]
            [hive-carto.carto-editing.certified-recipe :as certified-recipe]
            [hive-carto.cartography.formulas.test-profile :as test-profile]
            [hive-carto.cartography.verify.certificate :as certificate]
            [hive-carto.cartography.verify.producer :as producer]
            [hive-carto.cartography.verify.vocabulary :as vocabulary]
            [hive-carto.cartography.formulas.laws :as flaws]))

(defn identity-patch?
  "True when `p` contains no atomic operations."
  [p]
  (empty? (patch/flatten-patch p)))

(defn- all-target-status-meet
  [a b]
  (cond
    (or (= :fail a) (= :fail b)) :fail
    (or (= :skip a) (= :skip b)) :skip
    :else :ok))

(defn aggregate-ladders
  "Fold ladder reports across targets; fail and skip both block promotion."
  [ladders]
  (reduce (fn [statuses ladder]
            (merge-with all-target-status-meet
                        statuses
                        (producer/ladder->statuses ladder)))
          {}
          (or ladders [])))

(defn facet-statuses
  "Fold every reported verifier status, including orthogonal facets."
  [ladders]
  (reduce
   (fn [statuses {:keys [key status]}]
     (if-let [prior (get statuses key)]
       (assoc statuses key (all-target-status-meet prior status))
       (assoc statuses key status)))
   {}
   (mapcat :reports (or ladders []))))

(defn changed-qns
  "Stable string coverage anchors changed by `p`.

   Qualified-name operations use their qn. File-only operations use
   \"file:<path>\"."
  [p]
  (into #{}
        (keep (fn [op]
                (let [raw-qn (or (get-in op [:target :qn]) (:qn op))]
                  (or (when (and (some? raw-qn) (not (string? raw-qn)))
                        (str raw-qn))
                      (some-> (patch/op-qn op) str not-empty)
                      (when-let [file (:file op)]
                        (str "file:" file))))))
        (patch/flatten-patch p)))

(defn active-roles
  "Roles of non-noop delta operations. Slot metadata supplies missing roles."
  [entry delta]
  (let [slot->role (into {}
                         (map (juxt :slot :role))
                         (get-in entry [:blueprint :nses]))]
    (into #{}
          (keep (fn [{:keys [op role slot]}]
                  (when-not (= :noop op)
                    (or role (get slot->role slot) :unclassified))))
          (:ops delta))))

(defn role-cap-assessment
  "Configured caps that apply to the roles changed by `delta`."
  [entry delta]
  (let [roles      (active-roles entry delta)
        configured (or (get-in entry [:certify :per-role-cap]) {})
        applied    (select-keys configured roles)]
    {:active roles
     :configured configured
     :applied applied
     :effective (when (seq applied)
                  (reduce certificate/meet-tier :proof (vals applied)))}))

(defn apply-role-cap
  "Cap a certificate at the weakest cap of its active roles."
  [cert role-cap]
  (if-let [cap (:effective role-cap)]
    (-> cert
        (update :tier certificate/meet-tier cap)
        (assoc-in [:evidence :role-cap] role-cap))
    (assoc-in cert [:evidence :role-cap] role-cap)))

(defn- synthetic-ladder
  [statuses]
  {:reports
   (mapv (fn [[key status]]
           {:rung (or (vocabulary/tier-rank key) 0)
            :key key
            :status status
            :target {:source :formula-certifier}})
         (sort-by (comp str key) statuses))})

(defn- allowed-obligations
  [entry delta]
  (if (contains? delta :obligation-audit)
    (set (get-in delta [:obligation-audit :allowed]))
    (set (:obligations entry))))

(defn obligation-assessment
  "Run every declared-and-allowed obligation's check against the planned patch.

   Returns {:declared :met :unmet}. Only `:met` may witness a tier — a law whose
   check did not pass is not a weaker witness, it is a refuted claim."
  [entry delta patch]
  (let [declared (allowed-obligations entry delta)
        unmet    (flaws/unsatisfied declared {:entry entry :delta delta :patch patch})]
    {:declared declared
     :unmet    unmet
     :met      (set/difference declared unmet)}))

(defn- empty-coverage
  [p]
  {:changed-qns (changed-qns p)
   :statuses {}
   :covered-by {}
   :generative-cases 0})

(defn- resolve-test-profile
  [{:keys [entry test-profile required-facets]}]
  (let [declared (get-in entry [:certify :test-profile])
        profiles (remove nil? [declared test-profile])
        facets (reduce set/union
                       (set required-facets)
                       (map #(set (:required-facets %)) profiles))
        min-cases (reduce max
                          1
                          (keep :min-generative-cases profiles))
        waivers? (some #(contains? % :waivers) profiles)
        waivers (apply merge (map #(or (:waivers %) {}) profiles))]
    (when (seq facets)
      (cond-> {:required-facets facets
               :min-generative-cases min-cases}
        waivers? (assoc :waivers waivers)))))

(defn- attach-qa
  [cert profile coverage assessment]
  (cond-> cert
    coverage
    (assoc-in [:evidence :facet-coverage] coverage)

    profile
    (assoc-in [:evidence :test-profile] profile)

    assessment
    (-> (assoc-in [:evidence :test-assessment] assessment)
        (update :verdict certificate/combine-verdict (:verdict assessment)))))

(defn- enforce-report-failures
  [cert all-statuses]
  (if (some #(= :fail %) (vals all-statuses))
    (assoc cert :verdict :refuted)
    cert))

(defn certify
  "Pure formula certificate assembly.

   Input carries :entry, :delta, :patch and optional :ladders, :proofs,
   :test-profile, :required-facets, :facet-coverage, :phase and :evidence. The
   exact certificate identity is returned for a patch with no atomic operations.

   Every obligation the entry declares under this mode is CHECKED against the
   patch; only the ones that pass are handed on as tier witnesses, and any that
   fail refute the certificate.

   Neither phase runs an isomorphism check, so the ladder is this pipeline's
   `:structural` witness (`producer/structural-witnesses`)."
  [{:keys [entry delta patch ladders proofs facet-coverage phase evidence]
    :as input}]
  (let [statuses     (aggregate-ladders ladders)
        all-statuses (facet-statuses ladders)
        profile      (resolve-test-profile input)
        coverage     (when (or profile facet-coverage)
                       (or facet-coverage (empty-coverage patch)))
        assessment   (when profile (test-profile/assess profile coverage))
        role-cap     (role-cap-assessment entry delta)
        identity?    (identity-patch? patch)
        obligations  (obligation-assessment entry delta patch)
        evidence     (merge {:formula (:formula/id entry)
                             :phase phase
                             :ladders (vec (or ladders []))
                             :facet-statuses all-statuses
                             :obligation-assessment obligations}
                            evidence)
        cert         (if identity?
                       certificate/identity-certificate
                       (producer/certify-patch
                        patch
                        (constantly
                         {:ladder (synthetic-ladder statuses)
                          :structural-witness :ladder
                          :proofs (or proofs {})
                          :obligations (:met obligations)
                          :evidence evidence})))
        cert         (if identity?
                       cert
                       (cond-> (-> cert
                                   (apply-role-cap role-cap)
                                   (attach-qa profile coverage assessment)
                                   (enforce-report-failures all-statuses))
                         (seq (:unmet obligations))
                         (assoc :verdict :refuted)))]
    {:patch patch
     :certificate cert
     :statuses statuses
     :facet-statuses all-statuses
     :test-profile profile
     :facet-coverage coverage
     :assessment assessment
     :role-cap role-cap
     :obligations obligations
     :identity? identity?
     :policy (:certify entry)}))

(defn gate-decision
  "Project the certified-recipe Result gate into an explicit decision map."
  [certified required-tier]
  (let [required-tier (or required-tier :none)
        result (certified-recipe/gate
                (select-keys certified [:patch :certificate])
                required-tier)]
    (if (r/ok? result)
      {:pass? true
       :required-tier required-tier
       :tier (get-in certified [:certificate :tier])
       :verdict (get-in certified [:certificate :verdict])}
      {:pass? false
       :required-tier required-tier
       :tier (get-in certified [:certificate :tier])
       :verdict (get-in certified [:certificate :verdict])
       :reason (:error result)
       :details (dissoc result :error)})))

(defn- strongest-tier
  [declared requested]
  (let [floor (or declared :none)]
    (cond
      (nil? requested) floor
      (not (contains? certificate/tier-rank requested)) requested
      (not (contains? certificate/tier-rank floor)) floor
      (>= (long (certificate/tier-rank requested))
          (long (certificate/tier-rank floor))) requested
      :else floor)))

(defn gate-pre
  "Gate pre-certification at the strongest declared and requested tier."
  ([certified] (gate-pre certified {}))
  ([certified {:keys [required-tier]}]
   (gate-decision certified
                  (strongest-tier
                   (get-in certified [:policy :required-tier])
                   required-tier))))

(defn gate-post
  "Gate post-certification at the strongest policy and request tier."
  ([certified] (gate-post certified {}))
  ([certified {:keys [post-tier required-tier]}]
   (gate-decision
    certified
    (-> (get-in certified [:policy :post-tier])
        (strongest-tier required-tier)
        (strongest-tier post-tier)))))

(defn- unwrap-effect
  [label result]
  (cond
    (r/err? result)
    (throw (ex-info (str label " failed") {:label label :result result}))

    (r/ok? result) (:ok result)
    :else result))

(defn- run-stage
  [{:keys [materializer ladder-runner test-runner] :as input} phase gate-fn]
  (try
    (let [base-ctx     (assoc input :phase phase)
          materialized (when materializer
                         (unwrap-effect :materializer (materializer base-ctx)))
          runner-ctx   (assoc base-ctx :materialized materialized)
          ladders      (if (contains? input :ladders)
                         (:ladders input)
                         (when ladder-runner
                           (unwrap-effect :ladder-runner
                                          (ladder-runner runner-ctx))))
          test-result  (if (contains? input :test-result)
                         (:test-result input)
                         (when test-runner
                           (unwrap-effect :test-runner
                                          (test-runner runner-ctx))))
          coverage     (or (:facet-coverage input)
                           (:facet-coverage test-result)
                           (:coverage test-result))
          certified    (certify (cond-> (assoc input
                                               :phase phase
                                               :ladders (or ladders []))
                                  coverage (assoc :facet-coverage coverage)
                                  test-result
                                  (update :evidence merge
                                          {:test-result
                                           (dissoc test-result
                                                   :facet-coverage :coverage)})))
          gate         (gate-fn certified input)]
      (r/ok (cond-> (assoc certified :gate gate)
              materialized (assoc :materialized materialized)
              test-result (assoc :test-result test-result))))
    (catch Throwable t
      (r/err :formula/certify-effect
             {:phase phase
              :message (ex-message t)
              :data (ex-data t)}))))

(defn pre-certify
  "Collect injected pre-apply evidence, certify, and return an authoritative gate."
  [input]
  (run-stage input :pre gate-pre))

(defn post-certify
  "Collect injected post-apply evidence, certify, and return an authoritative gate."
  [input]
  (run-stage input :post gate-post))
