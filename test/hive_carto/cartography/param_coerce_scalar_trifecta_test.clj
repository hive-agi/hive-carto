(ns hive-carto.cartography.param-coerce-scalar-trifecta-test
  "Trifectas for the scalar/object leg of the wire boundary: which schemas
   name a kind, how text is read as that kind, and the combined boundary
   over the live op-schemas registry."
  (:require [clojure.test.check.generators :as gen]
            [hive-carto.cartography.param-coerce :as pc]
            [hive-test.trifecta :refer [deftrifecta]]))

;; =============================================================================
;; scalar-kind
;; =============================================================================

(def ^:private schema-cases
  {:int           {:type "integer"}
   :int-or-null   {:oneOf [{:type "integer"} {:type "null"}]}
   :int-or-text   {:oneOf [{:anyOf [{:type "integer"} {:type "string"}]} {:type "null"}]}
   :number-mixed  {:anyOf [{:type "number"} {:type "integer"} {:type "string"}]}
   :bool          {:oneOf [{:type "boolean"} {:type "null"}]}
   :bool-or-text  {:anyOf [{:type "boolean"} {:type "string"}]}
   :object        {:oneOf [{:type "object" :properties {}} {:type "null"}]}
   :object-or-text {:anyOf [{:type "object"} {:type "string"}]}
   :text          {:type "string"}
   :array         {:type "array" :items {:type "integer"}}
   :int-or-bool   {:anyOf [{:type "integer"} {:type "boolean"}]}
   :untyped       {:description "no type"}})

(def ^:private gen-schema
  (gen/fmap (fn [types] {:anyOf (mapv (fn [t] {:type t}) types)})
            (gen/vector (gen/elements ["integer" "number" "boolean" "object"
                                       "string" "array" "null"])
                        0 4)))

(defn- kind-ignoring-text
  "Mutant: string alternatives disqualify every kind (the pre-fix rule)."
  [schema]
  (let [alts  (if (or (:oneOf schema) (:anyOf schema))
                (concat (:oneOf schema) (:anyOf schema))
                [schema])
        types (set (map #(str (:type %)) (mapcat #(or (:anyOf %) [%]) alts)))
        types (disj types "null")]
    (case types
      #{"integer"} :int
      #{"boolean"} :bool
      #{"object"}  :object
      nil)))

(deftrifecta scalar-kind-contract
  hive-carto.cartography.param-coerce/scalar-kind
  {:golden-path "test/golden/hive-carto/param-scalar-kind.edn"
   :cases       schema-cases
   :gen         gen-schema
   :pred        #(contains? #{nil :int :number :bool :object} %)
   :mutations   [["always-nil" (fn [_] nil)]
                 ["text-disqualifies" kind-ignoring-text]
                 ["object-admits-text" (fn [s] (if (= s (:object-or-text schema-cases))
                                                 :object
                                                 (kind-ignoring-text s)))]]})

;; =============================================================================
;; coerce-scalar
;; =============================================================================

(def ^:private coerce-cases
  {:int-text      [:int "18"]
   :int-padded    [:int " 7 "]
   :int-word      [:int "src"]
   :int-typed     [:int 4]
   :number-real   [:number "0.5"]
   :number-int    [:number "3"]
   :number-nan    [:number "NaN"]
   :bool-true     [:bool "true"]
   :bool-false-uc [:bool "False"]
   :bool-junk     [:bool "yes"]
   :bool-typed    [:bool false]
   :object-json   [:object "{\"start\": {\"line\": 1, \"col\": 2}}"]
   :object-edn    [:object "{:start {:line 1}}"]
   :object-array  [:object "[1]"]
   :object-broken [:object "{unclosed"]
   :unknown-kind  [:other "1"]})

(def ^:private gen-coerce-args
  (gen/tuple (gen/elements [:int :number :bool :object :other])
             (gen/one-of [gen/string-alphanumeric
                          (gen/fmap str gen/large-integer)
                          (gen/fmap str gen/double)
                          (gen/elements ["true" "false" "TRUE" "{\"a\": 1}" "[1]"])
                          gen/large-integer
                          gen/boolean])))

(deftrifecta coerce-scalar-contract
  hive-carto.cartography.param-coerce/coerce-scalar
  {:golden-path "test/golden/hive-carto/param-coerce-scalar.edn"
   :cases       coerce-cases
   :apply?      true
   :gen         gen-coerce-args
   :mutations   [["identity" (fn [_ v] v)]
                 ["text-to-nil" (fn [_ v] (if (string? v) nil v))]
                 ["bool-strict-true" (fn [k v] (if (= :bool k) (= "true" v) v))]
                 ["int-any-number" (fn [k v]
                                     (if (and (= :int k) (string? v))
                                       (or (parse-double v) v)
                                       v))]]})

;; =============================================================================
;; coerce-wire-params over the live registry
;; =============================================================================

(def ^:private wire-cases
  {:write-form-target-line {:target-line "18" :target-col "3"}
   :delete-file-i-mean-it  {:i-mean-it "true"}
   :insert-form-preview    {:preview? "false"}
   :raw-splice-line-range  {:line-range "{\"start\": {\"line\": 4, \"col\": 8}, \"end\": {\"line\": 4, \"col\": 9}}"}
   :select-stays-text      {:select "count" :query "12"}
   :collections-still      {:qns "[\"a/b\"]" :limit "5"}
   :unreadable-left        {:target-line "x" :preview? "maybe" :line-range "[1]"}})

(def ^:private gen-wire-params
  (gen/map (gen/elements [:target-line :target-col :i-mean-it :preview? :line-range
                          :limit :select :query :qns])
           (gen/one-of [gen/string-alphanumeric
                        (gen/fmap str gen/large-integer)
                        (gen/elements ["true" "false" "{\"a\": 1}" "[\"x\"]"])])
           {:max-elements 5}))

(deftrifecta coerce-wire-params-contract
  hive-carto.cartography.param-coerce/coerce-wire-params
  {:golden-path "test/golden/hive-carto/param-coerce-wire.edn"
   :cases       wire-cases
   :gen         gen-wire-params
   :pred        map?
   :mutations   [["collection-leg-only" pc/coerce-collection-params]
                 ["scalar-leg-only" pc/coerce-scalar-params]]})
