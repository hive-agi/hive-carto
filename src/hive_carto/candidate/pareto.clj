(ns hive-carto.candidate.pareto
  "Deterministic bounded Pareto/beam search over explicit candidate points.
   All objectives are minimized. Abstentions remain incomparable: absence of
   evidence is never scored as zero."
  (:require
   [hive-contracts.candidate.world :as world]
   [hive-dsl.result :as r]
   [malli.core :as m]
   [hive-carto.candidate.certified-action]
   [hive-carto.candidate.transposition :as transposition]))

(def ObjectiveKeys
  [:vector {:min 1} :keyword])

(def ParetoPoint
  [:map {:closed true}
   [:pareto/id [:string {:min 1}]]
   [:pareto/objectives world/ObjectiveVector]
   [:pareto/value :any]])

(def SearchOptions
  [:map {:closed true}
   [:objective-keys ObjectiveKeys]
   [:beam-width {:optional true} pos-int?]
   [:max-depth {:optional true} nat-int?]
   [:max-explored {:optional true} pos-int?]
   [:max-results {:optional true} pos-int?]])

(def TruncationReason
  [:enum :beam-width :budget :depth :results])

(def SearchReport
  [:map {:closed true}
   [:search/results [:vector ParetoPoint]]
   [:search/explored nat-int?]
   [:search/depth nat-int?]
   [:search/truncated? :boolean]
   [:search/truncation-reasons [:set TruncationReason]]
   [:search/assurance world/Assurance]])

(def default-options
  {:beam-width 32
   :max-depth 8
   :max-explored 512
   :max-results 64})

(defn- measured-value
  [point objective]
  (let [{:metric/keys [status value]}
        (get-in point [:pareto/objectives objective])]
    (when (and (= :measured status) (number? value))
      value)))

(defn dominates?
  "True when `left` is no worse on every selected objective and strictly
   better on at least one. If either side abstains for any selected objective,
   the pair is conservatively incomparable."
  [objective-keys left right]
  (let [pairs (mapv (fn [objective]
                      [(measured-value left objective)
                       (measured-value right objective)])
                    objective-keys)]
    (and (every? (fn [[a b]]
                   (and (number? a) (number? b)))
                 pairs)
         (every? (fn [[a b]] (<= a b)) pairs)
         (some (fn [[a b]] (< a b)) pairs))))

(defn- rank-key
  [objective-keys point]
  [(mapv (fn [objective]
           (if-let [value (measured-value point objective)]
             [0 value]
             [1 0]))
         objective-keys)
   (:pareto/id point)])

(defn pareto-front
  "Return all non-dominated points in deterministic beam-rank order."
  [points objective-keys]
  (let [ordered (vec (sort-by #(rank-key objective-keys %) points))]
    (filterv
     (fn [point]
       (not-any? (fn [other]
                   (and (not= (:pareto/id point) (:pareto/id other))
                        (dominates? objective-keys other point)))
                 ordered))
     ordered)))

(defn- point-valid?
  [point]
  (m/validate ParetoPoint point))

(defn- conflicting-id
  [archive points]
  (or
   (some (fn [[id same-id]]
           (when (> (count (distinct same-id)) 1)
             id))
         (sort-by key (group-by :pareto/id points)))
   (some (fn [point]
           (let [id (:pareto/id point)]
             (when (and (contains? archive id)
                        (not= (get archive id) point))
               id)))
         (sort-by :pareto/id points))))

(defn- canonical-points
  [points objective-keys]
  (->> points
       (sort-by #(rank-key objective-keys %))
       (reduce (fn [{:keys [seen result] :as acc} point]
                 (let [id (:pareto/id point)]
                   (if (contains? seen id)
                     acc
                     {:seen (conj seen id)
                      :result (conj result point)})))
               {:seen #{}
                :result []})
       :result))

(defn- expand-points
  [expand points]
  (try
    (r/ok
     (vec
      (mapcat (fn [point]
                (or (expand point) []))
              points)))
    (catch Throwable t
      (r/err :pareto/expand-failed
             {:message (.getMessage t)}))))

(defn- finish-report
  [archive objective-keys max-results depth reasons]
  (let [front (pareto-front (vals archive) objective-keys)
        result-truncated? (> (count front) max-results)
        reasons (cond-> reasons
                  result-truncated? (conj :results))
        optimality (if (empty? reasons) :bounded :unknown)]
    (r/ok
     {:search/results (vec (take max-results front))
      :search/explored (count archive)
      :search/depth depth
      :search/truncated? (boolean (seq reasons))
      :search/truncation-reasons reasons
      :search/assurance
      (assoc world/default-assurance :optimality optimality)})))

(defn search
  "Explore a finite, caller-supplied expansion graph with deterministic beam
   ordering and a persistent Pareto archive.

   `expand` receives one ParetoPoint and must return a finite seq of points.
   The report claims `:bounded` optimality only if the reachable frontier is
   exhausted without beam, depth, budget, or result truncation. Otherwise it
   stays `:unknown`; this function never claims global optimality."
  [initial expand supplied-options]
  (let [options (merge default-options supplied-options)
        objective-keys (:objective-keys options)]
    (cond
      (not (m/validate SearchOptions options))
      (r/err :pareto/invalid-options
             {:options options
              :explain (m/explain SearchOptions options)})

      (not= (count objective-keys) (count (set objective-keys)))
      (r/err :pareto/duplicate-objectives
             {:objective-keys objective-keys})

      (not (ifn? expand))
      (r/err :pareto/invalid-expander
             {:expand expand})

      (not (and (vector? initial) (seq initial)))
      (r/err :pareto/invalid-initial
             {:initial initial})

      (not-every? point-valid? initial)
      (let [point (first (remove point-valid? initial))]
        (r/err :pareto/invalid-point
               {:point point
                :explain (m/explain ParetoPoint point)}))

      (> (count initial) (:max-explored options))
      (r/err :pareto/initial-exceeds-budget
             {:initial-count (count initial)
              :max-explored (:max-explored options)})

      (conflicting-id {} initial)
      (r/err :pareto/conflicting-point-id
             {:pareto/id (conflicting-id {} initial)})

      :else
      (let [initial (canonical-points initial objective-keys)
            initial-archive
            (into {} (map (juxt :pareto/id identity)) initial)]
        (loop [archive initial-archive
               frontier initial
               depth 0
               reasons #{}]
          (cond
            (empty? frontier)
            (finish-report archive
                           objective-keys
                           (:max-results options)
                           depth
                           reasons)

            (>= depth (:max-depth options))
            (finish-report archive
                           objective-keys
                           (:max-results options)
                           depth
                           (conj reasons :depth))

            (>= (count archive) (:max-explored options))
            (finish-report archive
                           objective-keys
                           (:max-results options)
                           depth
                           (conj reasons :budget))

            :else
            (let [ordered (vec (sort-by #(rank-key objective-keys %)
                                        frontier))
                  selected (vec (take (:beam-width options) ordered))
                  reasons (cond-> reasons
                            (> (count ordered) (count selected))
                            (conj :beam-width))
                  expanded (expand-points expand selected)]
              (if (r/err? expanded)
                expanded
                (let [children (:ok expanded)
                      invalid (first (remove point-valid? children))]
                  (cond
                    invalid
                    (r/err :pareto/invalid-generated-point
                           {:point invalid
                            :explain (m/explain ParetoPoint invalid)})

                    (conflicting-id archive children)
                    (r/err :pareto/conflicting-point-id
                           {:pareto/id
                            (conflicting-id archive children)})

                    :else
                    (let [new-points
                          (->> (canonical-points children objective-keys)
                               (remove #(contains? archive
                                                   (:pareto/id %)))
                               vec)
                          remaining (- (:max-explored options)
                                       (count archive))
                          admitted (vec (take remaining new-points))
                          reasons
                          (cond-> reasons
                            (> (count new-points) (count admitted))
                            (conj :budget))
                          archive
                          (into archive
                                (map (juxt :pareto/id identity))
                                admitted)]
                      (recur archive
                             admitted
                             (inc depth)
                             reasons))))))))))))

(def bounded-pareto-search
  "Explicit name for `search`, useful at orchestration boundaries."
  #'search)

(def CandidatePath
  "Objective-bearing path whose transitions are all strict CertifiedActions."
  [:map {:closed true}
   [:path/id world/Sha256]
   [:path/source world/WorldRef]
   [:path/target world/WorldRef]
   [:path/edges
    [:vector hive-carto.candidate.certified-action/CertifiedAction]]
   [:path/baseline world/ObjectiveVector]
   [:path/objectives world/ObjectiveVector]
   [:path/delta [:map-of :keyword number?]]
   [:path/migration-cost
    [:and number? [:fn (fn [n] (<= 0 n))]]]
   [:path/value {:optional true} :any]])

(def PathRejection
  [:map {:closed true}
   [:rejection/stage :keyword]
   [:rejection/error :keyword]
   [:rejection/path-id {:optional true} world/Sha256]
   [:rejection/detail {:optional true} :any]])

(def PathExpansionBatch
  [:map {:closed true}
   [:expansion/accepted [:vector :any]]
   [:expansion/rejected [:vector PathRejection]]])

(def PathSearchOptions
  [:map {:closed true}
   [:objective-keys ObjectiveKeys]
   [:beam-width {:optional true} pos-int?]
   [:max-depth {:optional true} nat-int?]
   [:max-explored {:optional true} pos-int?]
   [:max-results {:optional true} pos-int?]
   [:max-path-length {:optional true} nat-int?]
   [:max-migration-cost
    {:optional true}
    [:and number? [:fn (fn [n] (<= 0 n))]]]
   ;; Transposition table: a child whose canonical, order-independent state
   ;; key (`transposition/path-key`) was already admitted is not admitted
   ;; again. Default on.
   [:transposition? {:optional true} :boolean]
   ;; Optional qn dependency oracle (fn [qn-a qn-b] -> truthy) that only ever
   ;; makes the commutation test STRICTER.
   [:depends? {:optional true} ifn?]])

(def PathSearchReport
  [:map {:closed true}
   [:path-search/results [:vector CandidatePath]]
   [:path-search/explored nat-int?]
   [:path-search/depth nat-int?]
   [:path-search/rejected [:vector PathRejection]]
   [:path-search/budget PathSearchOptions]
   [:path-search/checked-domain
    [:map {:closed true}
     [:world-hashes [:set world/Sha256]]
     [:candidate-ids [:vector world/Sha256]]
     [:exhausted? :boolean]]]
   [:path-search/transpositions {:optional true} nat-int?]
   [:path-search/truncated? :boolean]
   [:path-search/truncation-reasons [:set :keyword]]
   [:path-search/assurance world/Assurance]])

(def default-path-options
  (assoc default-options
         :objective-keys [:cut-edge-count]
         :max-path-length 16
         :max-migration-cost 1000000
         :transposition? true))

(declare candidate-path?)

(defn- transposition-expander
  "Wrap a path expander so every accepted child whose canonical state key was
   already admitted is dropped and counted. Children that are not valid
   CandidatePaths pass through untouched, so the search still rejects them
   with their own typed reason."
  [expand depends? seen transpositions]
  (fn [parent]
    (let [result (expand parent)]
      (if (and (r/ok? result) (map? (:ok result))
               (sequential? (get-in result [:ok :expansion/accepted])))
        (r/ok
         (update (:ok result) :expansion/accepted
                 (fn [children]
                   (into []
                         (remove
                          (fn [child]
                            (when (candidate-path? child)
                              (let [k (transposition/path-key depends? child)]
                                (if (contains? @seen k)
                                  (do (swap! transpositions inc) true)
                                  (do (swap! seen conj k) false))))))
                         (sort-by #(or (:path/id %) (pr-str %)) children)))))
        result))))

(defn- metric-number [metric]
  (when (and (= :measured (:metric/status metric))
             (number? (:metric/value metric)))
    (:metric/value metric)))

(defn baseline-delta
  "Candidate-minus-baseline deltas for metrics measured on both sides."
  [baseline objectives]
  (into (sorted-map)
        (keep (fn [k]
                (let [before (metric-number (get baseline k))
                      after (metric-number (get objectives k))]
                  (when (and (number? before) (number? after))
                    [k (- after before)]))))
        (sort (into #{} (concat (keys baseline) (keys objectives))))))

(defn- path-id [path]
  (world/sha256
   [(:world/hash (:path/source path))
    (:world/hash (:path/target path))
    (mapv :edge/id (:path/edges path))
    (:path/baseline path)
    (:path/objectives path)
    (:path/migration-cost path)
    (:path/value path)]))

(defn- edge-chain-error [path]
  (let [edges (:path/edges path)
        source-hash (:world/hash (:path/source path))
        target-hash (:world/hash (:path/target path))]
    (cond
      (not (vector? edges))
      :pareto-path/invalid-edges

      (not-every?
       hive-carto.candidate.certified-action/certified-action?
       edges)
      :pareto-path/invalid-certified-action

      (and (empty? edges) (not= source-hash target-hash))
      :pareto-path/empty-transition

      (and (seq edges)
           (not= source-hash
                 (:world/hash (:edge/source (first edges)))))
      :pareto-path/source-mismatch

      (and (seq edges)
           (not= target-hash
                 (:world/hash (:edge/target (peek edges)))))
      :pareto-path/target-mismatch

      (some (fn [[left right]]
              (not= (:world/hash (:edge/target left))
                    (:world/hash (:edge/source right))))
            (partition 2 1 edges))
      :pareto-path/discontinuous

      :else nil)))

(defn candidate-path?
  "True only for schema-valid, hash-bound, continuous CertifiedAction paths."
  [path]
  (and (m/validate CandidatePath path)
       (nil? (edge-chain-error path))
       (= (:path/delta path)
          (baseline-delta (:path/baseline path)
                          (:path/objectives path)))
       (= (:path/id path) (path-id path))))

(defn make-candidate-path
  "Construct one hash-bound CandidatePath. Returns Result and never repairs a
   discontinuous or uncertified edge sequence."
  [{:keys [source target edges baseline objectives migration-cost value]
    :or {edges [] migration-cost 0}}]
  (let [source-check (world/verify-world source)
        target-check (world/verify-world target)
        path {:path/source source
              :path/target target
              :path/edges (if (vector? edges) edges (vec edges))
              :path/baseline baseline
              :path/objectives objectives
              :path/delta (baseline-delta baseline objectives)
              :path/migration-cost migration-cost
              :path/value value}
        path (assoc path :path/id (path-id path))
        chain-error (edge-chain-error path)]
    (cond
      (r/err? source-check)
      (r/err :pareto-path/invalid-source {:cause source-check})

      (r/err? target-check)
      (r/err :pareto-path/invalid-target {:cause target-check})

      (not (m/validate world/ObjectiveVector baseline))
      (r/err :pareto-path/invalid-baseline
             {:explain (m/explain world/ObjectiveVector baseline)})

      (not (m/validate world/ObjectiveVector objectives))
      (r/err :pareto-path/invalid-objectives
             {:explain (m/explain world/ObjectiveVector objectives)})

      (or (not (number? migration-cost)) (neg? migration-cost))
      (r/err :pareto-path/invalid-migration-cost
             {:migration-cost migration-cost})

      chain-error
      (r/err chain-error {:path path})

      (not (m/validate CandidatePath path))
      (r/err :pareto-path/invalid-path
             {:path path :explain (m/explain CandidatePath path)})

      :else (r/ok path))))

(defn- path->point [path]
  {:pareto/id (:path/id path)
   :pareto/objectives (:path/objectives path)
   :pareto/value path})

(defn- direct-extension? [parent child]
  (let [parent-edges (:path/edges parent)
        child-edges (:path/edges child)
        parent-count (count parent-edges)]
    (and (= (:world/hash (:path/source parent))
            (:world/hash (:path/source child)))
         (= (inc parent-count) (count child-edges))
         (= parent-edges (subvec child-edges 0 parent-count))
         (= (:world/hash (:path/target parent))
            (:world/hash (:edge/source (peek child-edges)))))))

(defn- path-rejection
  ([stage error detail]
   (path-rejection stage error nil detail))
  ([stage error path-id detail]
   (cond-> {:rejection/stage stage
            :rejection/error error}
     (some? path-id) (assoc :rejection/path-id path-id)
     (some? detail) (assoc :rejection/detail detail))))

(defn search-candidate-paths
  "Run deterministic bounded Pareto search over CertifiedAction paths.

   `expand` must return Result<PathExpansionBatch>. Invalid paths, non-direct
   extensions, migration/path budget refusals, and adapter failures stay in the
   typed rejection trace. Optimality is `:bounded` only when finite reachable
   frontier is exhausted without generic truncation or expansion failure."
  [initial expand supplied-options]
  (let [options (merge default-path-options supplied-options)]
    (cond
      (not (m/validate PathSearchOptions options))
      (r/err :pareto-path/invalid-options
             {:options options
              :explain (m/explain PathSearchOptions options)})

      (not (ifn? expand))
      (r/err :pareto-path/invalid-expander {:expand expand})

      (not (and (vector? initial) (seq initial)))
      (r/err :pareto-path/invalid-initial {:initial initial})

      (not-every? candidate-path? initial)
      (r/err :pareto-path/invalid-initial-path
             {:path (first (remove candidate-path? initial))})

      :else
      (let [rejected (atom [])
            checked-ids (atom (into #{} (map :path/id) initial))
            expansion-incomplete? (atom false)
            reject! (fn [rejection]
                      (swap! rejected conj rejection)
                      nil)
            transpositions (atom 0)
            expand (if (:transposition? options)
                     (transposition-expander
                      expand (:depends? options)
                      (atom (into #{}
                                  (map #(transposition/path-key
                                         (:depends? options) %))
                                  initial))
                      transpositions)
                     expand)
            wrapped-expand
            (fn [point]
              (let [parent (:pareto/value point)
                    result
                    (try
                      (expand parent)
                      (catch Throwable t
                        (r/err :pareto-path/expander-threw
                               {:exception-class (.getName (class t))
                                :message (.getMessage t)})))]
                (cond
                  (r/err? result)
                  (do
                    (reset! expansion-incomplete? true)
                    (reject!
                     (path-rejection :expansion (:error result)
                                     (:path/id parent) result))
                    [])

                  (not (r/ok? result))
                  (do
                    (reset! expansion-incomplete? true)
                    (reject!
                     (path-rejection :expansion
                                     :pareto-path/non-result-expansion
                                     (:path/id parent) result))
                    [])

                  (not (m/validate PathExpansionBatch (:ok result)))
                  (do
                    (reset! expansion-incomplete? true)
                    (reject!
                     (path-rejection
                      :expansion :pareto-path/invalid-expansion-batch
                      (:path/id parent)
                      {:batch (:ok result)
                       :explain
                       (m/explain PathExpansionBatch (:ok result))}))
                    [])

                  :else
                  (do
                    (swap! rejected into
                           (:expansion/rejected (:ok result)))
                    (into []
                          (keep
                           (fn [child]
                             (when-let [id (:path/id child)]
                               (swap! checked-ids conj id))
                             (cond
                               (not (candidate-path? child))
                               (reject!
                                (path-rejection
                                 :candidate :pareto-path/invalid-generated-path
                                 (:path/id child) {:path child}))

                               (not (direct-extension? parent child))
                               (reject!
                                (path-rejection
                                 :candidate :pareto-path/not-direct-extension
                                 (:path/id child)
                                 {:parent-id (:path/id parent)}))

                               (> (count (:path/edges child))
                                  (:max-path-length options))
                               (reject!
                                (path-rejection
                                 :budget :pareto-path/path-length-exhausted
                                 (:path/id child)
                                 {:max-path-length
                                  (:max-path-length options)}))

                               (> (:path/migration-cost child)
                                  (:max-migration-cost options))
                               (reject!
                                (path-rejection
                                 :budget :pareto-path/migration-cost-exhausted
                                 (:path/id child)
                                 {:max-migration-cost
                                  (:max-migration-cost options)}))

                               :else (path->point child))))
                          (sort-by #(or (:path/id %) (pr-str %))
                                   (:expansion/accepted (:ok result))))))))
            generic-options
            (select-keys options
                         [:objective-keys :beam-width :max-depth
                          :max-explored :max-results])
            result (search (mapv path->point initial)
                           wrapped-expand
                           generic-options)]
        (if (r/err? result)
          result
          (let [generic (:ok result)
                reasons
                (cond-> (:search/truncation-reasons generic)
                  @expansion-incomplete? (conj :expansion))
                truncated? (boolean (seq reasons))
                assurance
                (cond-> (:search/assurance generic)
                  @expansion-incomplete?
                  (assoc :optimality :unknown))
                report
                {:path-search/results
                 (mapv :pareto/value (:search/results generic))
                 :path-search/explored (:search/explored generic)
                 :path-search/depth (:search/depth generic)
                 :path-search/rejected
                 (vec
                  (sort-by
                   (juxt :rejection/stage :rejection/error
                         #(or (:rejection/path-id %) "")
                         #(pr-str (:rejection/detail %)))
                   @rejected))
                 :path-search/budget options
                 :path-search/checked-domain
                 {:world-hashes
                  (into #{} (map #(get-in % [:path/source :world/hash]))
                        initial)
                  :candidate-ids (vec (sort @checked-ids))
                  :exhausted? (not truncated?)}
                 :path-search/transpositions @transpositions
                 :path-search/truncated? truncated?
                 :path-search/truncation-reasons reasons
                 :path-search/assurance assurance}]
            (if (m/validate PathSearchReport report)
              (r/ok report)
              (r/err :pareto-path/invalid-report
                     {:report report
                      :explain (m/explain PathSearchReport report)}))))))))
