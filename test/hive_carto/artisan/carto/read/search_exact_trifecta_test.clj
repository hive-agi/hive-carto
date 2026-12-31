;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.artisan.carto.read.search-exact-trifecta-test
  "Exact opt-in regression for tag search and semantic-grep namespace filtering."
  (:require [clojure.string :as str]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-carto.artisan.carto.read.search :as search]
            [hive-carto.cartography.semantic-grep :as sg]))

(def ^:private namespaces ["acme.core" "acme.core.child" "acme.other" "acme.*"])
(def ^:private hits (mapv (fn [ns] {:ns ns}) namespaces))

(defn namespace-results
  "Return mode and both pipelines' matching namespaces for one pattern."
  [pattern]
  (let [matcher (@#'search/ns-pattern->matcher pattern)
        [name-pred _] (@#'search/name-pattern->pred "=core*")]
    [(search/ns-pattern-mode pattern)
     (mapv :ns (filter #(matcher (:ns %)) hits))
     (mapv :ns (sg/apply-secondary-filters {:ns-pattern pattern} hits))
     [(name-pred "=coreX") (name-pred "coreX")]]))

(def ^:private gen-pattern
  (gen/elements ["=acme.core" "=acme.*" "=missing" "acme.core"
                 "acme.*" "*core*" "" "other" "="]))

(deftrifecta namespace-exact-opt-in
  hive-carto.artisan.carto.read.search-exact-trifecta-test/namespace-results
  {:golden-path "test/golden/carto/namespace-exact.edn"
   :cases {:exact "=acme.core"
           :literal-star "=acme.*"
           :exact-miss "=missing"
           :bare-prefix "acme.core"
           :glob "acme.*"
           :blank ""}
   :gen gen-pattern
   :pred (fn [result]
           (and (vector? result) (= 4 (count result))
                (keyword? (first result))
                (every? vector? (rest result))
                (= [true false] (last result))))
   :num-tests 100
   :mutations
   [["treat-equals-as-ordinary-prefix"
     (fn [p]
       (let [p (str/replace p "=" "")]
         (namespace-results p)))]
    ["exact-every-bare-prefix"
     (fn [p]
       (if (= p "acme.core")
         [:exact ["acme.core"] ["acme.core"] [true false]]
         (namespace-results p)))]]})
