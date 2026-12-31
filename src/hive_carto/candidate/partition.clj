(ns hive-carto.candidate.partition
  "Deterministic finite partition candidates built from Carto's registered
   clustering implementations. Hard constraints are applied before candidates
   leave this namespace; objective scoring belongs downstream."
  (:require
   [clojure.set :as set]
   [clojure.string :as str]
   [hive-carto.artisan.action-algebra.action :as aa-action]
   [hive-carto.artisan.carto.suggest.clusterers.connected]
   [hive-carto.artisan.carto.suggest.clusterers.constraint]
   [hive-carto.artisan.carto.suggest.clusterers.greedy]
   [hive-carto.artisan.carto.suggest.clusterers.label-prop]
   [hive-carto.artisan.carto.suggest.protocols :as p]
   [hive-carto.candidate.objective :as objective]
   [hive-contracts.candidate.world :as world]
   [hive-dsl.result :as r]
   [malli.core :as m]
   [hive-carto.artisan.carto.suggest.solver]))

(def Qn
  [:string {:min 1}])

(def ClustererType
  [:enum
   :connected-components
   :constraint-solver
   :greedy-cohesion
   :label-propagation])

(def HardConstraints
  [:map {:closed true}
   [:min-size {:optional true} pos-int?]
   [:max-size {:optional true} pos-int?]
   [:max-partitions {:optional true} pos-int?]
   [:pinned-of {:optional true} objective/Assignment]
   [:allowed-labels-of {:optional true} [:map-of Qn [:set :any]]]
   [:owner-of {:optional true} [:map-of Qn :any]]
   [:max-owners-per-partition {:optional true} pos-int?]
   [:max-public-api-per-partition {:optional true} nat-int?]
   [:forbidden-label-edges
    {:optional true}
    [:set [:tuple :any :any]]]])

(def ClustererConfig
  [:map
   [:type ClustererType]
   [:min-size {:optional true} pos-int?]
   [:max-size {:optional true} pos-int?]
   [:max-iters {:optional true} pos-int?]
   [:iterations {:optional true} pos-int?]
   [:seed {:optional true} int?]])

(def GenerationOptions
  [:map {:closed true}
   [:constraints {:optional true} HardConstraints]
   [:clusterer-configs {:optional true} [:vector ClustererConfig]]
   [:seed-layouts {:optional true} [:vector objective/Assignment]]
   [:projection
    {:optional true}
    [:map {:closed true}
     [:source-ns [:string {:min 1}]]
     [:source-file [:string {:min 1}]]
     [:target-ns-prefix {:optional true} [:string {:min 1}]]
     [:target-directory {:optional true} [:string {:min 1}]]]]
   [:max-actions-per-candidate {:optional true} pos-int?]
   [:min-alternatives {:optional true} nat-int?]
   [:max-candidates {:optional true} pos-int?]])

(def SplitTarget
  [:map {:closed true}
   [:target-ns [:string {:min 1}]]
   [:target-file [:string {:min 1}]]
   [:source-qns [:vector {:min 1} Qn]]
   [:visibility [:= :public]]])

(def PartitionMoveAction
  "Generator-friendly closed AA subset emitted by namespace partitioning."
  [:map {:closed true}
   [:adt/type [:= :Action]]
   [:adt/variant [:= :action/move-form]]
   [:qn [:string {:min 1}]]
   [:to-file [:string {:min 1}]]])

(def PartitionProjection
  "Preview-only input for existing split-namespace recipe plus same move intent
   represented in closed Action ADT."
  [:map {:closed true}
   [:projection/recipe [:= :carto/split-namespace]]
   [:projection/request
    [:map {:closed true}
     [:source-ns [:string {:min 1}]]
     [:source-file [:string {:min 1}]]
     [:partition [:vector {:min 1} SplitTarget]]
     [:preview? [:= true]]]]
   [:projection/actions [:vector PartitionMoveAction]]
   [:projection/migration-cost nat-int?]])

(def LayoutCandidate
  [:map {:closed true}
   [:partition/id world/Sha256]
   [:partition/layout objective/Assignment]
   [:partition/blocks [:vector [:set Qn]]]
   [:partition/baseline? :boolean]
   [:partition/origin [:enum :baseline :seed :clusterer]]
   [:partition/generator {:optional true} ClustererType]
   [:partition/projection {:optional true} PartitionProjection]])

(defn move-identity
  "Semantic identity of a move action: what moves, and where to. A non-move
   action has none, and so can never realize a layout's projection."
  [action]
  (when (= :action/move-form (:adt/variant action))
    (let [qn (:qn action)
          to-file (:to-file action)]
      (when (and (string? qn) (seq qn) (string? to-file) (seq to-file))
        [qn to-file]))))

(defn projected-moves
  "The move identities this candidate's inert split projection calls for."
  [layout]
  (into #{}
        (keep move-identity)
        (get-in layout [:partition/projection :projection/actions])))

(defn realizes?
  "True when `action` is one of the moves `layout` calls for. A layout with no
   projection calls for nothing, so nothing realizes it."
  [layout action]
  (let [identity (move-identity action)]
    (and (some? identity)
         (contains? (projected-moves layout) identity))))

(def GenerationResult
  [:map {:closed true}
   [:partition/candidates [:vector {:min 1} LayoutCandidate]]
   [:partition/feasible-count nat-int?]
   [:partition/rejected-count nat-int?]])

(def default-options
  {:constraints {}
   :seed-layouts []
   :max-actions-per-candidate 256
   :min-alternatives 3
   :max-candidates 24})

(defn canonical-blocks
  "Return a label-independent, stable representation of an assignment."
  [assignment]
  (->> assignment
       (reduce-kv (fn [blocks qn label]
                    (update blocks label (fnil conj #{}) qn))
                  {})
       vals
       (sort-by (fn [block] (vec (sort block))))
       vec))

(defn feasible?
  "True when `assignment` is a complete partition satisfying every hard
   constraint. No objective is evaluated here."
  [graph assignment constraints]
  (let [{:keys [min-size
                max-size
                max-partitions
                pinned-of
                allowed-labels-of
                owner-of
                max-owners-per-partition
                max-public-api-per-partition
                forbidden-label-edges]}
        constraints
        nodes (:nodes graph)
        blocks (canonical-blocks assignment)
        public-api
        (when (some? max-public-api-per-partition)
          (hive-carto.artisan.carto.suggest.solver/cluster-public-surface
           (:edges graph)
           assignment))]
    (and (= nodes (set (keys assignment)))
         (every? (fn [block]
                   (<= min-size (count block) max-size))
                 blocks)
         (or (nil? max-partitions)
             (<= (count blocks) max-partitions))
         (every? (fn [[qn label]]
                   (= label (get assignment qn)))
                 pinned-of)
         (every? (fn [[qn allowed]]
                   (contains? allowed (get assignment qn)))
                 allowed-labels-of)
         (or
          (nil? max-owners-per-partition)
          (every?
           (fn [block]
             (and (every? #(contains? owner-of %) block)
                  (<= (count (into #{} (map owner-of) block))
                      max-owners-per-partition)))
           blocks))
         (or
          (nil? max-public-api-per-partition)
          (every?
           (fn [label]
             (<= (count (get public-api label #{}))
                 max-public-api-per-partition))
           (set (vals assignment))))
         (every? (fn [[from to]]
                   (not (contains? forbidden-label-edges
                                   [(get assignment from)
                                    (get assignment to)])))
                 (:edges graph)))))

(defn- normalize-constraints
  [node-count constraints]
  (merge {:min-size 1
          :max-size (max 1 node-count)
          :pinned-of {}
          :allowed-labels-of {}
          :owner-of {}
          :max-owners-per-partition
          (when (seq (:owner-of constraints))
            (or (:max-owners-per-partition constraints) 1))
          :forbidden-label-edges #{}}
         constraints))

(defn- constraints-consistent?
  [nodes {:keys [min-size
                 max-size
                 max-partitions
                 pinned-of
                 allowed-labels-of
                 owner-of
                 max-owners-per-partition]}]
  (and (<= min-size max-size)
       (or (nil? max-partitions) (pos? max-partitions))
       (set/subset? (set (keys pinned-of)) nodes)
       (set/subset? (set (keys allowed-labels-of)) nodes)
       (set/subset? (set (keys owner-of)) nodes)
       (or (nil? max-owners-per-partition)
           (= nodes (set (keys owner-of))))))

(defn- default-clusterer-configs
  [node-count {:keys [min-size max-size]}]
  (let [midpoint (quot (+ min-size max-size) 2)
        caps (->> [2 3 4 midpoint max-size]
                  (filter #(<= min-size % max-size))
                  distinct
                  sort)]
    (vec
     (concat
      (map (fn [cap]
             {:type :greedy-cohesion
              :min-size min-size
              :max-size cap})
           caps)
      [{:type :label-propagation
        :min-size min-size
        :max-size max-size
        :max-iters 20}
       {:type :constraint-solver
        :min-size min-size
        :max-size max-size
        :size-lo min-size
        :size-hi max-size
        :iterations (max 100 (* 25 node-count))
        :seed 42}
       {:type :connected-components
        :min-size min-size
        :max-size max-size}]))))

(defn- clusterer-result
  [graph config]
  (try
    (let [clusterer (p/make-clusterer config)
          opts (select-keys config [:min-size :max-size])]
      (r/ok (vec (p/cluster clusterer graph opts))))
    (catch Throwable t
      (r/err :partition/clusterer-failed
             {:clusterer (:type config)
              :message (.getMessage t)}))))

(defn- cluster-proposals
  [graph configs]
  (loop [remaining configs
         proposals []]
    (if-let [config (first remaining)]
      (let [result (clusterer-result graph config)]
        (if (r/err? result)
          result
          (recur (next remaining)
                 (conj proposals
                       {:origin :clusterer
                        :generator (:type config)
                        :clusters (:ok result)}))))
      (r/ok proposals))))

(defn- generated-label
  [members]
  [:partition/generated (world/sha256 (vec (sort members)))])

(defn- clusters->layout
  [baseline nodes clusters]
  (let [clusters (->> clusters
                      (map set)
                      (remove empty?)
                      (sort-by (fn [members] (vec (sort members))))
                      vec)
        members (mapcat seq clusters)]
    (when (and (set/subset? (set members) nodes)
               (= (count members) (count (set members))))
      (reduce (fn [layout block]
                (reduce (fn [m qn]
                          (assoc m qn (generated-label block)))
                        layout
                        block))
              baseline
              clusters))))

(defn- proposal-layout
  [baseline nodes {:keys [layout clusters]}]
  (if layout
    layout
    (clusters->layout baseline nodes clusters)))

(defn- parent-directory
  [path]
  (let [separator (str/last-index-of path "/")]
    (if (and separator (pos? separator))
      (subs path 0 separator)
      ".")))

(defn project-action-sequence
  "Project canonical blocks into preview input for Carto's existing
   `split-namespace` recipe and an equivalent deterministic AA move sequence.

   This function is inert: it creates data only and never invokes the recipe,
   touches files, or commits an action."
  [blocks {:keys [source-ns source-file target-ns-prefix target-directory]}]
  (let [prefix (or target-ns-prefix (str source-ns ".partition"))
        directory (or target-directory (parent-directory source-file))
        targets
        (mapv
         (fn [block]
           (let [block-hash (world/sha256 (vec (sort block)))
                 suffix (subs block-hash 0 12)]
             {:target-ns (str prefix ".p" suffix)
              :target-file (str directory "/partition_" suffix ".clj")
              :source-qns (vec (sort block))
              :visibility :public}))
         blocks)
        actions
        (into []
              (mapcat
               (fn [{:keys [target-file source-qns]}]
                 (map (fn [qn]
                        (aa-action/action :action/move-form
                                          {:qn qn :to-file target-file}))
                      source-qns)))
              targets)]
    {:projection/recipe :carto/split-namespace
     :projection/request
     {:source-ns source-ns
      :source-file source-file
      :partition targets
      :preview? true}
     :projection/actions actions
     :projection/migration-cost (count actions)}))

(defn- candidate
  [baseline-blocks projection-options proposal layout blocks]
  (let [baseline? (= baseline-blocks blocks)]
    (cond->
     {:partition/id (world/sha256 [:partition/layout blocks])
      :partition/layout layout
      :partition/blocks blocks
      :partition/baseline? baseline?
      :partition/origin (:origin proposal)}
      (:generator proposal)
      (assoc :partition/generator (:generator proposal))

      (and (not baseline?) projection-options)
      (assoc :partition/projection
             (project-action-sequence blocks projection-options)))))

(defn- select-feasible
  [graph baseline constraints projection-options max-actions proposals]
  (let [nodes (:nodes graph)
        baseline-blocks (canonical-blocks baseline)]
    (reduce
     (fn [{:keys [seen candidates rejected] :as acc} proposal]
       (let [layout (proposal-layout baseline nodes proposal)]
         (if (and layout (feasible? graph layout constraints))
           (let [blocks (canonical-blocks layout)]
             (if (contains? seen blocks)
               (assoc acc :rejected (inc rejected))
               (let [value (candidate baseline-blocks
                                      projection-options
                                      proposal
                                      layout
                                      blocks)
                     action-count
                     (get-in value
                             [:partition/projection
                              :projection/migration-cost]
                             0)]
                 (if (<= action-count max-actions)
                   {:seen (conj seen blocks)
                    :candidates (conj candidates value)
                    :rejected rejected}
                   (assoc acc :rejected (inc rejected))))))
           (assoc acc :rejected (inc rejected)))))
     {:seen #{}
      :candidates []
      :rejected 0}
     proposals)))

(defn generate
  "Generate a deterministic finite candidate set.

   Baseline is always first. By default at least three distinct feasible
   alternatives are required; otherwise generation returns an honest
   `:partition/insufficient-feasible-candidates` error."
  [graph baseline supplied-options]
  (let [options (merge default-options supplied-options)]
    (cond
      (not (m/validate objective/Graph graph))
      (r/err :partition/invalid-graph
             {:graph graph
              :explain (m/explain objective/Graph graph)})

      (not (m/validate objective/Assignment baseline))
      (r/err :partition/invalid-baseline
             {:baseline baseline
              :explain (m/explain objective/Assignment baseline)})

      (not= (:nodes graph) (set (keys baseline)))
      (r/err :partition/incomplete-baseline
             {:expected (:nodes graph)
              :actual (set (keys baseline))})

      (not (m/validate GenerationOptions options))
      (r/err :partition/invalid-options
             {:options options
              :explain (m/explain GenerationOptions options)})

      :else
      (let [constraints (normalize-constraints
                         (count (:nodes graph))
                         (:constraints options))
            min-alternatives (:min-alternatives options)
            max-candidates (:max-candidates options)]
        (cond
          (not (constraints-consistent? (:nodes graph) constraints))
          (r/err :partition/inconsistent-constraints
                 {:constraints constraints})

          (< max-candidates (inc min-alternatives))
          (r/err :partition/inconsistent-options
                 {:min-alternatives min-alternatives
                  :max-candidates max-candidates})

          (not (feasible? graph baseline constraints))
          (r/err :partition/infeasible-baseline
                 {:baseline baseline
                  :constraints constraints})

          :else
          (let [configs (if (contains? supplied-options :clusterer-configs)
                          (:clusterer-configs options)
                          (default-clusterer-configs
                           (count (:nodes graph))
                           constraints))
                clustered (cluster-proposals graph configs)]
            (if (r/err? clustered)
              clustered
              (let [proposals (into
                               [{:origin :baseline
                                 :layout baseline}]
                               (concat
                                (map (fn [layout]
                                       {:origin :seed
                                        :layout layout})
                                     (:seed-layouts options))
                                (:ok clustered)))
                    {:keys [candidates rejected]}
                    (select-feasible graph baseline constraints
                                     (:projection options)
                                     (:max-actions-per-candidate options)
                                     proposals)
                    selected (vec (take max-candidates candidates))
                    alternatives (count (remove :partition/baseline?
                                                selected))]
                (if (< alternatives min-alternatives)
                  (r/err :partition/insufficient-feasible-candidates
                         {:required-alternatives min-alternatives
                          :actual-alternatives alternatives
                          :feasible-count (count selected)
                          :rejected-count rejected})
                  (r/ok
                   {:partition/candidates selected
                    :partition/feasible-count (count selected)
                    :partition/rejected-count rejected}))))))))))
