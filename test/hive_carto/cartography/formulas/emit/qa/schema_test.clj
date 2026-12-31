(ns hive-carto.cartography.formulas.emit.qa.schema-test
  "Value-object and boundary coverage for QA context/facet emission."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.formulas.emit.names :as names]
            [hive-carto.cartography.formulas.emit.qa.ctx :as ctx]
            [hive-carto.cartography.formulas.emit.qa.facets :as facets]
            [hive-carto.cartography.formulas.emit.qa.schema :as schema]
            [hive-carto.cartography.formulas.emit.registry-plan :as rplan]
            [hive-schemas.test :as hst]
            [hive-spi.schema.registry :as reg]
            [malli.core :as m]))

(def ^:private fixture-bindings
  {:base-ns "qa.fixture"
   :base-path "qa/fixture"
   :port-name 'Store
   :methods [{:name 'fetch
              :args '[id]
              :in-schema :qa.fixture/id
              :out-schema :qa.fixture/value}
             {:name 'entry-count
              :args []
              :in-schema [:map]
              :out-schema :qa.fixture/count}]
   :adapters [{:key :memory}]
   :value-objects
   {:qa.fixture/id [:int {:min 0 :max 20}]
    :qa.fixture/value [:string {:min 1 :max 8}]
    :qa.fixture/count [:int {:min 0 :max 20}]}})

(def ^:private fixture-names
  (names/derive-names fixture-bindings))

(def ^:private fixture-registry-plan
  (rplan/formula-registry-plan fixture-bindings))

(def ^:private fixture-ctx
  (ctx/method-ctx fixture-bindings fixture-names fixture-registry-plan
                  (first (:methods fixture-bindings))))

(hst/deftrifecta-from-schema qa-ctx-value
  clojure.core/identity
  {:in schema/QaCtx
   :out schema/QaCtx
   :rel (fn [in out] (= in out))
   :contract true
   :mutation true
   :num-tests 25})

(hst/deftrifecta-from-schema qa-facet-result-value
  clojure.core/identity
  {:in schema/QaFacetResult
   :out schema/QaFacetResult
   :rel (fn [in out] (= in out))
   :contract true
   :mutation true
   :num-tests 25})

(deftest qa-schemas-are-registered-and-closed
  (doseq [[schema-key value]
          [[:hive.formula/qa-ctx fixture-ctx]
           [:hive.formula/qa-facet-result
            (facets/qa-facet :qa/property fixture-ctx)]]]
    (testing (str schema-key)
      (let [registered (reg/schema schema-key)]
        (is (some? registered))
        (is (m/validate registered value))
        (is (not (m/validate registered (assoc value :unexpected true))))))))

(deftest method-ctx-centralizes-names-not-facet-local-form-symbols
  (is (m/validate schema/QaCtx fixture-ctx)
      (pr-str (m/explain schema/QaCtx fixture-ctx)))
  (is (not-any? #(contains? fixture-ctx %)
                [:port-sym :port-arg :core-sym])
      "facet-local source symbols are derived where emitted")
  (is (every? #(contains? fixture-ctx %)
              [:schema-schema-qn :port-schema-qn :memory-factory-qn
               :boundary-qn :boundary-anchor])
      "qualified names and anchors remain in the single naming oracle")
  (is (= "qa.fixture.boundary/fetch!" (:boundary-qn fixture-ctx)))
  (is (= "file:src/qa/fixture/boundary.clj"
         (:boundary-anchor fixture-ctx))))

(deftest all-five-facets-return-typed-self-consistent-results
  (is (= [:qa/trifecta :qa/property :qa/mutation :qa/golden :qa/integration]
         facets/facet-order))
  (doseq [facet-key facets/facet-order]
    (testing (str facet-key)
      (let [{:keys [test-vars forms manifest] :as result}
            (facets/qa-facet facet-key fixture-ctx)
            declared (set (map #(str (:test-ns fixture-ctx) "/" %) test-vars))]
        (is (m/validate schema/QaFacetResult result)
            (pr-str (m/explain schema/QaFacetResult result)))
        (is (seq forms))
        (is (= declared (set (map :test-var manifest))))
        (is (every? seq (map :subjects manifest)))
        (is (every? seq (map :covers manifest)))))))

(deftest function-contracts-name-the-value-objects
  (let [schemas (m/function-schemas :clj)
        ctx-out
        (-> schemas
            (get-in ['hive-carto.cartography.formulas.emit.qa.ctx
                     'method-ctx :schema])
            m/children
            last)
        facet-out
        (-> schemas
            (get-in ['hive-carto.cartography.formulas.emit.qa.facets
                     'qa-facet :schema])
            m/children
            last)
        facet-result (facets/qa-facet :qa/property fixture-ctx)]
    (is (m/validate ctx-out fixture-ctx))
    (is (not (m/validate ctx-out (assoc fixture-ctx :unexpected true))))
    (is (m/validate facet-out facet-result))
    (is (not (m/validate facet-out
                         (assoc facet-result :unexpected true))))))
