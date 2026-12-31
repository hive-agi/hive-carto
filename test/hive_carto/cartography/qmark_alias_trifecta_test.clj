(ns hive-carto.cartography.qmark-alias-trifecta-test
  "Schema, property and mutation checks for the JSON-safe `?` aliases. The
   friction: a client sent `apply_?`, `preview_?` and `allow-ns-spec-loss_?`,
   normalize-params minted junk `:apply-?` keys, and raw-splice previewed
   instead of writing while write-form refused despite the override."
  (:require [clojure.test :refer [deftest is]]
            [clojure.test.check.generators :as gen]
            [hive-schemas.test :as hst]
            [hive-test.properties :refer [defprop-metamorphic]]
            [hive-carto.cartography.handlers.common :as common]
            [hive-carto.cartography.param-alias :as param-alias]))

(def ^:private stems
  {"preview_"              "preview"
   "preview_?"             "preview"
   "apply_?"               "apply"
   "allow-ns-spec-loss_?"  "allow-ns-spec-loss"
   "allow_ns_spec_loss_?"  "allow_ns_spec_loss"
   "required_tier"         nil
   "preview?"              nil
   "file"                  nil
   "_"                     nil
   "_?"                    nil})

(def ^:private KeyName (into [:enum] (keys stems)))

(defn- stem-law [n out] (= (get stems n) out))

(hst/deftrifecta-from-schema qmark-alias-stem-contract
  #'param-alias/qmark-alias-stem
  {:in KeyName
   :out [:maybe :string]
   :rel stem-law
   :contract true
   :num-tests 40
   :seed 0
   :n-cases 10})

(def ^:private flags ["apply" "preview" "allow-ns-spec-loss" "dry-run" "verify"])

(def ^:private gen-call
  (gen/fmap (fn [[flag v]] {:flag flag :v v})
            (gen/tuple (gen/elements flags) gen/boolean)))

(defn- normalized-flag
  "The value normalize-params lands on the canonical `?` key for one flag."
  [{:keys [flag v spelling]}]
  (get (common/normalize-params {(str flag spelling) v}) (keyword (str flag "?"))))

(defprop-metamorphic underscore-qmark-spelling-lands-on-the-canonical-key
  normalized-flag
  #(assoc % :spelling "_?")
  =
  (gen/fmap #(assoc % :spelling "?") gen-call)
  {:num-tests 60})

(defprop-metamorphic underscore-spelling-lands-on-the-canonical-key
  normalized-flag
  #(assoc % :spelling "_")
  =
  (gen/fmap #(assoc % :spelling "?") gen-call)
  {:num-tests 60})

(deftest a-canonical-key-the-caller-set-wins-over-its-alias
  (is (false? (:apply? (common/normalize-params {"apply?" false "apply_?" true})))))

(deftest no-junk-key-is-minted
  (is (= #{:apply? :preview? :apply_? :preview_?}
         (set (keys (common/normalize-params {"apply_?" true "preview_?" false}))))))
