(ns hive-carto.candidate.partition-carto
  "Carto-backed enrichment for pure partition candidates.

   The pure generator owns finite deterministic clustering and constraints.
   This adapter reuses Carto's existing cut/min-cut oracle and split-namespace
   recipe to prove that candidates are projectable before objective scoring."
  (:require
   [hive-carto.artisan.carto.read.cut-edges :as cut-edges]
   [hive-carto.artisan.carto.recipes.split-ns :as split-ns]
   [hive-carto.candidate.partition :as partition]
   [hive-contracts.candidate.world :as world]
   [hive-dsl.result :as r]
   [malli.core :as m]))

(def SeamEvidence
  [:map {:closed true}
   [:seam/qns [:vector {:min 1} [:string {:min 1}]]]
   [:seam/analysis :map]
   [:seam/hash world/Sha256]])

(def CartoRejection
  [:map {:closed true}
   [:rejection/candidate-id world/Sha256]
   [:rejection/stage [:enum :seam :split-preview]]
   [:rejection/error :keyword]
   [:rejection/detail {:optional true} :any]])

(def CartoGenerationReport
  [:map {:closed true}
   [:partition/candidates [:vector {:min 1} :map]]
   [:partition/feasible-count pos-int?]
   [:partition/rejected-count nat-int?]
   [:partition/carto-rejected [:vector CartoRejection]]])

(defprotocol IPartitionSeamOracle
  (analyze-seam
    [oracle request]
    "Return Result<cut-edge/min-cut analysis> for one candidate block."))

(defprotocol ISplitRecipePreviewer
  (preview-split
    [previewer request]
    "Return Result<inert split-namespace recipe preview>."))

(defrecord CartoSeamOracle []
  IPartitionSeamOracle
  (analyze-seam [_ request]
    (let [result (cut-edges/compute-cut-edges request)]
      (cond
        (r/ok? result) result
        (r/err? result) result
        :else
        (r/err :partition-carto/non-result-seam
               {:returned result})))))

(defrecord CartoSplitRecipePreviewer []
  ISplitRecipePreviewer
  (preview-split [_ request]
    (let [result (split-ns/split-namespace
                  (assoc request :preview? true))]
      (if (:error result)
        (r/err :partition-carto/split-preview-failed
               {:detail result})
        (r/ok result)))))

(defn carto-ports
  "Concrete production adapters over Carto's shipped seam and split surfaces."
  []
  {:seam-oracle (->CartoSeamOracle)
   :split-previewer (->CartoSplitRecipePreviewer)})

(defn- ports-error
  [{:keys [seam-oracle split-previewer]}]
  (cond
    (not (satisfies? IPartitionSeamOracle seam-oracle))
    (r/err :partition-carto/invalid-seam-oracle)

    (not (satisfies? ISplitRecipePreviewer split-previewer))
    (r/err :partition-carto/invalid-split-previewer)

    :else nil))

(defn- invoke-result
  [stage thunk]
  (try
    (let [result (thunk)]
      (cond
        (r/ok? result) result
        (r/err? result) result
        :else
        (r/err :partition-carto/non-result
               {:stage stage :returned result})))
    (catch Throwable t
      (r/err :partition-carto/adapter-threw
             {:stage stage
              :exception-class (.getName (class t))
              :message (.getMessage t)}))))

(defn- seam-evidence
  [oracle scope block]
  (let [qns (vec (sort block))
        result
        (invoke-result
         :seam
         #(analyze-seam oracle {:qns qns :scope scope}))]
    (if (r/err? result)
      result
      (let [analysis (:ok result)
            evidence
            {:seam/qns qns
             :seam/analysis analysis
             :seam/hash (world/sha256 [qns analysis])}]
        (if (m/validate SeamEvidence evidence)
          (r/ok evidence)
          (r/err :partition-carto/invalid-seam-evidence
                 {:evidence evidence
                  :explain (m/explain SeamEvidence evidence)}))))))

(defn- analyze-blocks
  [oracle scope blocks]
  (loop [remaining blocks
         evidence []]
    (if-let [block (first remaining)]
      (let [result (seam-evidence oracle scope block)]
        (if (r/err? result)
          (assoc result :partition-carto/stage :seam)
          (recur (next remaining)
                 (conj evidence (:ok result)))))
      (r/ok evidence))))

(defn- split-evidence
  [previewer request]
  (let [result
        (invoke-result :split-preview
                       #(preview-split previewer request))]
    (if (r/err? result)
      (assoc result :partition-carto/stage :split-preview)
      (let [preview (:ok result)]
        (if (not= true (:dry-run preview))
          (assoc
           (r/err :partition-carto/non-preview-split
                  {:preview preview})
           :partition-carto/stage :split-preview)
          (r/ok
           {:split-preview/request request
            :split-preview/result preview
            :split-preview/hash
            (world/sha256 [request preview])}))))))

(defn- enrich-candidate
  [ports scope candidate]
  (if (:partition/baseline? candidate)
    (r/ok (assoc candidate :partition/seam-evidence []))
    (let [projection (:partition/projection candidate)
          request (:projection/request projection)]
      (cond
        (nil? projection)
        (assoc (r/err :partition-carto/missing-projection)
               :partition-carto/stage :split-preview)

        (not= :carto/split-namespace
              (:projection/recipe projection))
        (assoc
         (r/err :partition-carto/foreign-recipe
                {:recipe (:projection/recipe projection)})
         :partition-carto/stage :split-preview)

        (not= true (:preview? request))
        (assoc (r/err :partition-carto/non-preview-request)
               :partition-carto/stage :split-preview)

        :else
        (r/let-ok
         [seams
          (analyze-blocks
           (:seam-oracle ports) scope (:partition/blocks candidate))
          split
          (split-evidence (:split-previewer ports) request)]
         (r/ok
          (assoc candidate
                 :partition/seam-evidence seams
                 :partition/split-preview split)))))))

(defn- rejection
  [candidate result]
  {:rejection/candidate-id (:partition/id candidate)
   :rejection/stage (or (:partition-carto/stage result) :seam)
   :rejection/error (:error result)
   :rejection/detail
   (dissoc result :error :partition-carto/stage)})

(defn- enrich-report
  [ports scope report min-alternatives]
  (loop [remaining (:partition/candidates report)
         accepted []
         rejected []]
    (if-let [candidate (first remaining)]
      (let [result (enrich-candidate ports scope candidate)]
        (if (r/ok? result)
          (recur (next remaining) (conj accepted (:ok result)) rejected)
          (recur (next remaining) accepted
                 (conj rejected (rejection candidate result)))))
      (let [alternatives (count (remove :partition/baseline? accepted))
            enriched
            {:partition/candidates accepted
             :partition/feasible-count (count accepted)
             :partition/rejected-count
             (+ (:partition/rejected-count report) (count rejected))
             :partition/carto-rejected rejected}]
        (cond
          (< alternatives min-alternatives)
          (r/err :partition-carto/insufficient-projectable-candidates
                 {:required-alternatives min-alternatives
                  :actual-alternatives alternatives
                  :report enriched})

          (not (m/validate CartoGenerationReport enriched))
          (r/err :partition-carto/invalid-report
                 {:report enriched
                  :explain (m/explain CartoGenerationReport enriched)})

          :else (r/ok enriched))))))

(defn generate-from-carto
  "Generate constrained candidates, then reuse Carto seam/min-cut and split
   recipe previews before allowing candidates downstream for scoring.

   Context requires :scope. Options must include partition :projection
   coordinates so the shipped split recipe can render inert patches."
  [ports graph baseline options {:keys [scope]}]
  (if-let [invalid (ports-error ports)]
    invalid
    (cond
      (not (and (string? scope) (not-empty scope)))
      (r/err :partition-carto/invalid-scope {:scope scope})

      (nil? (:projection options))
      (r/err :partition-carto/missing-projection-options)

      :else
      (let [generated (partition/generate graph baseline options)
            min-alternatives
            (:min-alternatives
             (merge partition/default-options options))]
        (if (r/err? generated)
          generated
          (enrich-report
           ports scope (:ok generated) min-alternatives))))))
