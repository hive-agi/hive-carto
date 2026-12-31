(ns hive-carto.cartography.formulas.emit.registry-plan
  (:require [clojure.string :as str]
            [malli.core :as m]
            [malli.generator :as mg]
            [malli.registry :as mr]))

(declare executable-schema-types owned-schema-key? executable-schema-data? schema-analysis topological-schema-order formula-registry-plan)

(def executable-schema-types
  "Caller schemas may describe data, never executable predicates/contracts."
  #{:fn :function :=>})

(defn owned-schema-key?
  [base-ns schema-key]
  (let [owner (namespace schema-key)]
    (and owner
         (or (= base-ns owner)
             (str/starts-with? owner (str base-ns "."))))))

(defn executable-schema-data?
  "Syntactic fallback used only when Malli cannot compile a form."
  [form]
  (boolean
   (some (fn [node]
           (and (vector? node)
                (contains? executable-schema-types (first node))))
         (tree-seq coll? seq form))))

(defn schema-analysis
  "Compile `form` against a closed discovery registry. Return exact local refs
   found in Malli schema positions; literal map keys/enum values are ignored."
  [base-ns discovery-registry local-keys form]
  (let [nested-registry?
        (boolean
         (some (fn [node]
                 (and (map? node) (contains? node :registry)))
               (tree-seq coll? seq form)))]
    (if nested-registry?
      {:error {:reason :nested-schema-registry}}
      (try
        (let [refs (volatile! #{})
              violation (volatile! nil)
              compiled (m/schema form {:registry discovery-registry})]
          (m/walk
           compiled
           (fn [schema path _children _options]
             (let [schema-type (m/type schema)
                   schema-form (m/form schema)
                   reference
                   (case schema-type
                     :malli.core/schema schema-form
                     :ref (peek schema-form)
                     nil)]
               (when (and (nil? @violation)
                          (contains? (or (m/properties schema) {}) :registry))
                 (vreset! violation
                          {:reason :nested-schema-registry :path path}))
               (when (and (nil? @violation)
                          (contains? executable-schema-types schema-type))
                 (vreset! violation
                          {:reason :executable-predicate-form
                           :schema-type schema-type
                           :path path}))
               (when (and reference (contains? local-keys reference))
                 (vswap! refs conj reference)))
             schema))
          (if-let [error @violation]
            {:error error}
            {:refs @refs :schema compiled}))
        (catch Exception exception
          (let [data (ex-data exception)
                reference (or (get-in data [:data :schema])
                              (get-in data [:data :ref]))
                reason (cond
                         (executable-schema-data? form)
                         :executable-predicate-form

                         (and (qualified-keyword? reference)
                              (not (owned-schema-key? base-ns reference)))
                         :cross-project-schema-ref

                         (keyword? reference)
                         :unknown-schema-ref

                         :else
                         :invalid-schema-form)]
            {:error (cond-> {:reason reason}
                      reference (assoc :reference reference))}))))))

(defn topological-schema-order
  "Deterministic dependencies-first order, or the closed cycle witness set."
  [dependencies]
  (loop [remaining dependencies
         order []]
    (if (empty? remaining)
      {:order order}
      (let [ready (->> remaining
                       (keep (fn [[schema-key refs]]
                               (when (empty? refs) schema-key)))
                       (sort-by str)
                       vec)]
        (if (empty? ready)
          {:error {:field :value-objects
                   :reason :cyclic-schema-refs
                   :keys (into (sorted-set) (keys remaining))}}
          (let [ready-set (set ready)]
            (recur
             (into (sorted-map)
                   (comp
                    (remove (comp ready-set key))
                    (map (fn [[schema-key refs]]
                           [schema-key (apply disj refs ready)])))
                   remaining)
             (into order ready))))))))

(defn formula-registry-plan
  "Compiler-owned closed registry plan. Global Malli/hive registries are never
   consulted. Local keys are stubbed during dependency discovery, making cycle
   detection finite before the real registry is constructed."
  [bindings]
  (let [base-ns (:base-ns bindings)
        schemas (or (:value-objects bindings) {})
        local-keys (set (keys schemas))
        discovery-registry
        (mr/composite-registry
         (m/default-schemas)
         (zipmap local-keys (repeat :any)))
        analyses
        (mapv (fn [schema-key]
                [schema-key
                 (schema-analysis base-ns
                                  discovery-registry
                                  local-keys
                                  (get schemas schema-key))])
              (sort-by str local-keys))
        analysis-error
        (some (fn [[schema-key {:keys [error]}]]
                (when error
                  (assoc error :field :value-objects :key schema-key)))
              analyses)]
    (if analysis-error
      {:error analysis-error}
      (let [dependencies
            (into (sorted-map)
                  (map (fn [[schema-key {:keys [refs]}]]
                         [schema-key refs]))
                  analyses)
            ordering (topological-schema-order dependencies)]
        (if-let [error (:error ordering)]
          {:error error}
          {:schemas schemas
           :dependencies dependencies
           :load-order (:order ordering)
           :discovery-registry discovery-registry
           :registry (mr/composite-registry (m/default-schemas) schemas)})))))

(defn gen-value
  "Deterministic sample value compiled against the formula-local registry."
  [registry-plan form]
  (try
    (mg/generate
     (m/schema form {:registry (:registry registry-plan)})
     {:seed 42 :size 5})
    (catch Exception _
      (throw (ex-info "invalid method schema for render-time generation"
                      {::invalid-schema form})))))