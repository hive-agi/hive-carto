(ns hive-carto.cartography.formulas.emit.safety
  (:require [clojure.string :as str]
            [hive-carto.cartography.formulas.emit.names :as names]
            [hive-carto.cartography.formulas.schema :as fsch]
            [malli.core :as m]
            [hive-carto.cartography.formulas.emit.registry-plan :as rplan]))

(declare expected-base-path reserved-base-ns? project-relative-file? method-safety-error method-semantic-error adapter-safety-error value-object-safety-error schema-contract-safety-error multi-safety-error binding-safety-error)

(defn expected-base-path [base-ns]
  (some-> base-ns
          (str/replace "." "/")
          (str/replace "-" "_")))

(defn reserved-base-ns? [base-ns]
  (boolean
   (some #(or (= % base-ns)
              (str/starts-with? base-ns (str % ".")))
         #{"clojure" "java" "javax" "sun"})))

(defn project-relative-file? [file]
  (and (string? file)
       (not (str/blank? file))
       (not (str/starts-with? file "/"))
       (not (str/includes? file "\\"))
       (let [segments (str/split file #"/")]
         (and (> (count segments) 1)
              (every?
               #(boolean (re-matches #"[A-Za-z0-9][A-Za-z0-9_-]*" %))
               (butlast segments))
              (boolean
               (re-matches #"[A-Za-z0-9][A-Za-z0-9_.-]*"
                           (last segments)))))))

(defn method-safety-error [methods]
  (some
   (fn [[idx method]]
     (cond
       (not (map? method))
       {:field :methods :index idx :reason :expected-map}

       (not (hive-carto.cartography.formulas.schema/safe-unqualified-symbol?
             (:name method)))
       {:field :methods :index idx :member :name :reason :unsafe-identifier}

       (not (and (vector? (:args method))
                 (every?
                  hive-carto.cartography.formulas.schema/safe-unqualified-symbol?
                  (:args method))))
       {:field :methods :index idx :member :args :reason :unsafe-identifier}

       (not (hive-carto.cartography.formulas.schema/safe-schema-form?
             (:in-schema method)))
       {:field :methods :index idx :member :in-schema :reason :executable-form}

       (not (hive-carto.cartography.formulas.schema/safe-schema-form?
             (:out-schema method)))
       {:field :methods :index idx :member :out-schema :reason :executable-form}

       (and (contains? method :doc)
            (not (hive-carto.cartography.formulas.schema/safe-doc-string?
                  (:doc method))))
       {:field :methods :index idx :member :doc :reason :unsafe-doc}

       :else nil))
   (map-indexed vector methods)))

(defn method-semantic-error
  "Reject source/test identifiers that collide after dip-port lowering."
  [bindings]
  (let [methods (:methods bindings)
        port-arg
        (some-> (:port-name bindings) str names/camel->kebab symbol)
        duplicates
        (fn [xs]
          (into (sorted-set)
                (keep (fn [[x n]] (when (> n 1) x)))
                (frequencies xs)))
        arg-error
        (some
         (fn [[idx {:keys [args]}]]
           (cond
             (seq (duplicates args))
             {:field :methods
              :index idx
              :member :args
              :reason :duplicate-method-args
              :collisions (duplicates args)}

             (some #{port-arg} args)
             {:field :methods
              :index idx
              :member :args
              :reason :port-arg-collision
              :collision port-arg}

             (some #{'this} args)
             {:field :methods
              :index idx
              :member :args
              :reason :protocol-receiver-collision
              :collision 'this}

             :else nil))
         (map-indexed vector methods))
        test-suffixes
        ["-tests-conformance"
         "-tests-relation"
         "-tests-contract"
         "-delegation-property"
         "-mutation"
         "-golden"
         "-boundary-integration"]
        generated-test-vars
        (mapcat
         (fn [method]
           (map #(str (:name method) %) test-suffixes))
         methods)
        test-var-collisions (duplicates generated-test-vars)
        normalized-method-collisions
        (duplicates (map #(names/camel->kebab (str (:name %))) methods))]
    (or
     arg-error
     (when (seq test-var-collisions)
       {:field :methods
        :reason :generated-test-var-collision
        :collisions test-var-collisions})
     (when (seq normalized-method-collisions)
       {:field :methods
        :reason :normalized-method-name-collision
        :collisions normalized-method-collisions}))))

(def adapter-kinds
  "Closed set of declared adapter kinds. Only :non-throwing makes an adapter
   lawful for the :test/lsp facet; an absent :kind stays a throwing stub."
  #{:non-throwing :throwing})

(defn adapter-safety-error [adapters]
  (some
   (fn [[idx adapter]]
     (cond
       (not (map? adapter))
       {:field :adapters :index idx :reason :expected-map}

       (not (hive-carto.cartography.formulas.schema/safe-unqualified-keyword?
             (:key adapter)))
       {:field :adapters :index idx :member :key :reason :unsafe-identifier}

       (and (contains? adapter :fields)
            (not (and
                  (vector? (:fields adapter))
                  (every?
                   hive-carto.cartography.formulas.schema/safe-unqualified-symbol?
                   (:fields adapter)))))
       {:field :adapters :index idx :member :fields :reason :unsafe-identifier}

       (and (contains? adapter :kind)
            (not (contains? adapter-kinds (:kind adapter))))
       {:field :adapters :index idx :member :kind :reason :unknown-adapter-kind
        :allowed adapter-kinds}

       :else nil))
   (map-indexed vector adapters)))

(defn value-object-safety-error
  "Reject executable, foreign, unknown, cyclic, and colliding local schemas."
  [bindings]
  (let [value-objects (:value-objects bindings)
        base-ns (:base-ns bindings)
        registry-keys (when (map? value-objects) (vec (keys value-objects)))
        port-key
        (when (and base-ns (:port-name bindings))
          (keyword base-ns
                   (names/camel->kebab (str (:port-name bindings)))))]
    (or
     (when-not (map? value-objects)
       {:field :value-objects :reason :expected-map})
     (some
      (fn [[schema-key schema-form]]
        (cond
          (not (and (qualified-keyword? schema-key)
                    (fsch/safe-keyword?
                     schema-key)))
          {:field :value-objects
           :key schema-key
           :reason :unsafe-schema-key}

          (not (fsch/safe-schema-form?
                schema-form))
          {:field :value-objects
           :key schema-key
           :reason :executable-form}

          :else nil))
      value-objects)
     (when-not (= (count registry-keys)
                  (count (distinct registry-keys)))
       {:field :value-objects
        :reason :duplicate-registry-key})
     (when-let [schema-key
                (first (remove #(rplan/owned-schema-key? base-ns %)
                               registry-keys))]
       {:field :value-objects
        :key schema-key
        :base-ns base-ns
        :reason :registry-key-outside-base-namespace})
     (when-let [schema-key
                (first
                 (sort-by str
                          (filter #(contains? (m/default-schemas) %)
                                  registry-keys)))]
       {:field :value-objects
        :key schema-key
        :reason :builtin-registry-key-collision
        :collides-with :malli-default-registry})
     (when (some #{port-key} registry-keys)
       {:field :value-objects
        :key port-key
        :reason :registry-key-collision
        :collides-with :generated-port-schema})
     (:error (rplan/formula-registry-plan bindings)))))

(defn schema-contract-safety-error
  "Resolve every declared input/output against the same closed registry plan."
  [bindings]
  (let [registry-plan (rplan/formula-registry-plan bindings)]
    (when-not (:error registry-plan)
      (let [method-forms
            (mapcat
             (fn [[index method]]
               [{:field :methods
                 :index index
                 :member :in-schema
                 :form (:in-schema method)}
                {:field :methods
                 :index index
                 :member :out-schema
                 :form (:out-schema method)}])
             (map-indexed vector (:methods bindings)))
            multi-forms
            (cond-> []
              (contains? bindings :in-schema)
              (conj {:field :in-schema :form (:in-schema bindings)})
              (contains? bindings :out-schema)
              (conj {:field :out-schema :form (:out-schema bindings)}))]
        (some
         (fn [{:keys [form] :as location}]
           (when-let [error
                      (:error
                       (rplan/schema-analysis
                        (:base-ns bindings)
                        (:discovery-registry registry-plan)
                        (set (keys (:schemas registry-plan)))
                        form))]
             (merge (dissoc location :form) error)))
         (concat method-forms multi-forms))))))

(defn multi-safety-error [bindings]
  (or
   (when (and (contains? bindings :multi-name)
              (not
               (hive-carto.cartography.formulas.schema/safe-unqualified-symbol?
                (:multi-name bindings))))
     {:field :multi-name :reason :unsafe-identifier})
   (when (and (contains? bindings :dispatch-key)
              (not (hive-carto.cartography.formulas.schema/safe-keyword?
                    (:dispatch-key bindings))))
     {:field :dispatch-key :reason :unsafe-keyword})
   (when (and (contains? bindings :in-schema)
              (not (hive-carto.cartography.formulas.schema/safe-schema-form?
                    (:in-schema bindings))))
     {:field :in-schema :reason :executable-form})
   (when (and (contains? bindings :out-schema)
              (not (hive-carto.cartography.formulas.schema/safe-schema-form?
                    (:out-schema bindings))))
     {:field :out-schema :reason :executable-form})
   (some
    (fn [[idx variant]]
      (cond
        (not (and (map? variant)
                  (hive-carto.cartography.formulas.schema/safe-keyword?
                   (:key variant))))
        {:field :variants :index idx :member :key :reason :unsafe-keyword}

        (and (contains? variant :doc)
             (not (hive-carto.cartography.formulas.schema/safe-doc-string?
                   (:doc variant))))
        {:field :variants :index idx :member :doc :reason :unsafe-doc}

        :else nil))
    (map-indexed vector (:variants bindings)))
   (some
    (fn [[idx rewrite]]
      (cond
        (not
         (hive-carto.cartography.formulas.schema/safe-qualified-name?
          (:qn rewrite)))
        {:field :rewrites :index idx :member :qn :reason :unsafe-qualified-name}

        (and (contains? rewrite :subject-arg)
             (not
              (hive-carto.cartography.formulas.schema/safe-unqualified-symbol?
               (:subject-arg rewrite))))
        {:field :rewrites :index idx :member :subject-arg
         :reason :unsafe-identifier}

        :else nil))
    (map-indexed vector (:rewrites bindings)))))

(defn binding-safety-error [bindings]
  (or
   (when-not (hive-carto.cartography.formulas.schema/legal-clojure-ns?
              (:base-ns bindings))
     {:field :base-ns :reason :unsafe-namespace})
   (when (and (string? (:base-ns bindings))
              (reserved-base-ns? (:base-ns bindings)))
     {:field :base-ns :reason :reserved-namespace})
   (when-not
    (hive-carto.cartography.formulas.schema/project-relative-path?
     (:base-path bindings))
     {:field :base-path :reason :unsafe-path})
   (when (and (string? (:base-ns bindings))
              (string? (:base-path bindings))
              (not= (expected-base-path (:base-ns bindings))
                    (:base-path bindings)))
     {:field :base-path :reason :namespace-path-mismatch})
   (when-not
    (hive-carto.cartography.formulas.schema/project-relative-path?
     (or (:src-dir bindings) "src"))
     {:field :src-dir :reason :unsafe-path})
   (when-not
    (hive-carto.cartography.formulas.schema/project-relative-path?
     (or (:test-dir bindings) "test"))
     {:field :test-dir :reason :unsafe-path})
   (when (and (contains? bindings :port-name)
              (not
               (hive-carto.cartography.formulas.schema/safe-unqualified-symbol?
                (:port-name bindings))))
     {:field :port-name :reason :unsafe-identifier})
   (when (and (contains? bindings :description)
              (not (hive-carto.cartography.formulas.schema/safe-doc-string?
                    (:description bindings))))
     {:field :description :reason :unsafe-doc})
   (when (contains? bindings :methods)
     (method-safety-error (:methods bindings)))
   (when (contains? bindings :methods)
     (method-semantic-error bindings))
   (when (contains? bindings :adapters)
     (adapter-safety-error (:adapters bindings)))
   (when (contains? bindings :value-objects)
     (value-object-safety-error bindings))
   (when (contains? bindings :value-objects)
     (schema-contract-safety-error bindings))
   (multi-safety-error bindings)
   (when (and (contains? bindings :harvest-arg)
              (not
               (hive-carto.cartography.formulas.schema/safe-unqualified-symbol?
                (:harvest-arg bindings))))
     {:field :harvest-arg :reason :unsafe-identifier})))
