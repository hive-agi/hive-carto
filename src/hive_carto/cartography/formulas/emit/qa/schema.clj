(ns hive-carto.cartography.formulas.emit.qa.schema
  "Malli value objects crossing the QA emitter's ctx -> facet boundary."
  (:require [hive-spi.schema.registry :as reg]))

(def QaFacetKey
  [:enum :qa/trifecta :qa/property :qa/mutation :qa/golden :qa/integration])

(def QaCtx
  "Closed per-method context. QNs and anchors stay centralized here even when
   only one facet cites them: they are names, and one naming oracle prevents
   source/manifest divergence. Formula bindings and the registry plan remain
   compiler inputs because the golden seed must cover every port method."
  [:map {:closed true}
   [:bindings :map]
   [:names :map]
   [:registry-plan :map]
   [:base-ns :string]
   [:mname :symbol]
   [:mname-str :string]
   [:args [:vector :symbol]]
   [:no-args? :boolean]
   [:in-forms [:vector :any]]
   [:out-schema :any]
   [:qa-args [:vector :symbol]]
   [:expected-calls [:vector [:vector :any]]]
   [:spy-form :any]
   [:core-call :any]
   [:generator-bindings [:vector :any]]
   [:fixed-out :any]
   [:fixed-args [:vector :any]]
   [:test-ns :string]
   [:core-qn :string]
   [:port-qn :string]
   [:boundary-qn :string]
   [:memory-factory-qn :string]
   [:core-anchor :string]
   [:port-anchor :string]
   [:schema-anchor :string]
   [:memory-anchor :string]
   [:boundary-anchor :string]
   [:schema-schema-qn :string]
   [:schema-validate-qn :string]
   [:schema-generator-qn :string]
   [:port-schema-qn :string]])

(def QaManifestEntry
  [:map {:closed true}
   [:facet :keyword]
   [:test-var :string]
   [:engine :keyword]
   [:subjects [:set :string]]
   [:covers [:set :string]]
   [:planned-cases {:optional true} pos-int?]
   [:oracle {:optional true} :keyword]])

(def QaFacetResult
  "One facet's emitted forms and the manifest rows naming their test vars."
  [:map {:closed true}
   [:test-vars [:vector {:min 1} :string]]
   [:forms [:vector {:min 1} :any]]
   [:manifest [:vector {:min 1} QaManifestEntry]]])

(def registered-keys
  (reg/register-all!
   {:hive.formula/qa-ctx QaCtx
    :hive.formula/qa-facet-result QaFacetResult}))
