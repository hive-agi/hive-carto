;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.recipes.clojure-idiomatic-trifecta-test
  "deftrifecta for the clojure-idiomatic EDN recipe pack (M3.x).

   Pins six syntactic simplifications:
     - when-not-of-not          (when (not p) b)        → (when-not p b)
     - if-not-of-not            (if (not p) a b)        → (if-not p a b)
     - into-vec-map-to-mapv     (into [] (map f c))     → (mapv f c)
     - into-vec-filter-to-filterv (into [] (filter p c)) → (filterv p c)
     - eq-nil-to-nil-pred       (= nil x)               → (nil? x)
     - not-nil-pred-to-some     (not (nil? x))          → (some? x)

   Subject: `idiomatic-port` — given (recipe-key, source-str), runs
   the registered EDN recipe through `data-scan/scan-source`."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [clojure.test.check.generators :as gen]
            [hive-carto.cartography.recipes.core :as registry]
            [hive-carto.cartography.recipes.data-scan :as ds]
            [hive-carto.cartography.recipes.loader :as loader]
            [hive-test.trifecta :refer [deftrifecta]]))

;; =============================================================================
;; Fixture — load EDN packs once
;; =============================================================================

(use-fixtures :once
  (fn [f]
    (loader/load-edn-recipes!)
    (f)))

;; =============================================================================
;; Subject
;; =============================================================================

(defn idiomatic-port
  "Run an EDN-registered recipe against `source`."
  [recipe-key source]
  (let [entry (registry/get-recipe recipe-key)
        spec  (ds/entry->spec entry)]
    (vec (ds/scan-source source spec))))

(defn- project-hit
  [h]
  {:old (:old-body-str h)
   :new (-> h :suggestion :new-body)})

(defn- project-hits [hits] (mapv project-hit hits))

;; =============================================================================
;; Generators — recipe-key × random source
;; =============================================================================

(def ^:private gen-recipe-key
  (gen/elements
   [:when-not-of-not
    :if-not-of-not
    :into-vec-map-to-mapv
    :into-vec-filter-to-filterv
    :eq-nil-to-nil-pred
    :not-nil-pred-to-some]))

(def ^:private gen-source
  (gen/elements
   ["(ns a) (defn f [] (when (not p) :x))"
    "(ns a) (defn f [] (if (not p) 1 2))"
    "(ns a) (defn f [] (into [] (map inc [1 2 3])))"
    "(ns a) (defn f [] (into [] (filter even? [1 2 3])))"
    "(ns a) (defn f [] (= nil x))"
    "(ns a) (defn f [] (not (nil? y)))"
    "(ns a) (defn f [] 42)" ; no match
    "" ; empty
    "{{ malformed"]))

(def ^:private gen-args (gen/tuple gen-recipe-key gen-source))

;; =============================================================================
;; Trifecta — golden + property + mutation
;; =============================================================================

(deftrifecta clojure-idiomatic-contract
  hive-carto.cartography.recipes.clojure-idiomatic-trifecta-test/idiomatic-port
  {:golden-path "test/golden/cartography/recipes/clojure-idiomatic.edn"
   :apply?      true
   :cases
   {:when-not-of-not
    [:when-not-of-not
     "(ns a) (defn f [] (when (not p) :x))"]

    :if-not-of-not
    [:if-not-of-not
     "(ns a) (defn f [] (if (not p) 1 2))"]

    :into-vec-map
    [:into-vec-map-to-mapv
     "(ns a) (defn f [] (into [] (map inc [1 2 3])))"]

    :into-vec-filter
    [:into-vec-filter-to-filterv
     "(ns a) (defn f [] (into [] (filter even? [1 2 3])))"]

    :eq-nil
    [:eq-nil-to-nil-pred
     "(ns a) (defn f [] (= nil x))"]

    :not-nil-pred
    [:not-nil-pred-to-some
     "(ns a) (defn f [] (not (nil? y)))"]

    ;; Cross-recipe miss: when-not-of-not against an if/not site
    :no-match-cross-recipe
    [:when-not-of-not
     "(ns a) (defn f [] (if (not p) 1 2))"]}

   :xf            project-hits
   :gen           gen-args
   :pred          vector?
   :num-tests     60
   :mutations     [["always-empty" (fn [& _] [])]
                   ["always-nil"   (fn [& _] nil)]
                   ["bogus-shape"  (fn [_ _] [{:wrong "shape"}])]]})

;; =============================================================================
;; Direct unit assertions
;; =============================================================================

(deftest captures-flow-through
  (testing "?p capture renders into when-not template"
    (let [hits (idiomatic-port
                :when-not-of-not
                "(ns x) (defn f [] (when (not (some-pred? a b)) :result))")]
      (is (= 1 (count hits)))
      (is (= "(when-not (some-pred? a b) :result)"
             (-> hits first :suggestion :new-body))))))

(deftest if-not-preserves-both-branches
  (testing "?then and ?else captures both flow through"
    (let [hits (idiomatic-port
                :if-not-of-not
                "(ns x) (defn f [] (if (not (= a b)) (foo) (bar 42)))")]
      (is (= 1 (count hits)))
      (is (= "(if-not (= a b) (foo) (bar 42))"
             (-> hits first :suggestion :new-body))))))

(deftest no-match-on-irrelevant-source
  (testing "totality: non-matching source returns []"
    (is (= [] (idiomatic-port :when-not-of-not
                              "(ns x) (defn f [] 42)")))))

(deftest multiple-sites-emit-multiple-hits
  (testing "every match emits its own hit (no early-exit)"
    (let [hits (idiomatic-port
                :eq-nil-to-nil-pred
                "(ns x) (defn f [a b] [(= nil a) (= nil b)])")]
      (is (= 2 (count hits))))))
