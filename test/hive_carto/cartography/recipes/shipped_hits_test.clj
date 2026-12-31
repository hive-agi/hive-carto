;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.recipes.shipped-hits-test
  "Every shipped data recipe keeps its BASE hit set under strict containers:
   a site the lenient base (5345955) matched in a list or a #() is still hit,
   by the recipe itself or by its explicit `-reader-fn` twin. Vector sites
   are dropped on purpose (a call pattern never matches a binding vector)."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-carto.cartography.recipes.data-scan :as data-scan]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-test.golden :as golden]))

(def ^:private fixture
  "Source holding every shipped recipe's call site, its #() twin, a vector
   holding the same symbols, and the idiom sites."
  "(ns fixture.recipes
  (:import [java.time Instant ZonedDateTime LocalDateTime LocalDate]))

(defn stamps []
  [(System/currentTimeMillis)
   (java.lang.System/currentTimeMillis)
   (Instant/now) (java.time.Instant/now)
   (ZonedDateTime/now) (java.time.ZonedDateTime/now)
   (LocalDateTime/now) (java.time.LocalDateTime/now)
   (LocalDate/now) (java.time.LocalDate/now)])

(def thunks
  [#(System/currentTimeMillis) #(java.lang.System/currentTimeMillis)
   #(Instant/now) #(java.time.Instant/now)
   #(ZonedDateTime/now) #(java.time.ZonedDateTime/now)
   #(LocalDateTime/now) #(java.time.LocalDateTime/now)
   #(LocalDate/now) #(java.time.LocalDate/now)])

(def not-calls
  '[[System/currentTimeMillis] [Instant/now] [= nil x] [not (nil? x)]])

(defn idioms [p xs]
  (when (not p) (prn xs))
  (if (not p) 1 2)
  (into [] (map inc xs))
  (into [] (filter odd? xs))
  (= nil p)
  (not (nil? p))
  (filter #(= nil %) xs)
  (remove #(not (nil? %)) xs))
")

(def ^:private shipped-files
  ["carto/recipes/ttrack_port_clocks.edn" "carto/recipes/clojure_idiomatic.edn"])

(def ^:private shipped-entries
  "Every entry of every shipped recipe file, as the loader reads it."
  (vec (mapcat #(edn/read-string (slurp (io/resource %))) shipped-files)))

(def ^:private twin-suffix "-reader-fn")

(defn- base-name
  "The recipe name an entry's hits count toward: a `-reader-fn` twin counts
   toward the recipe it mirrors."
  [entry]
  (let [n (:name entry)]
    (if (str/ends-with? n twin-suffix)
      (subs n 0 (- (count n) (count twin-suffix)))
      n)))

(defn- sites
  "The [line col match-str] of every hit `data-scan/scan-source` reports for
   `entry` on `source`."
  [source entry]
  (mapv (juxt :line :col :old-body-str)
        (data-scan/scan-source source (data-scan/entry->spec entry))))

(defn- vector-site?
  [[_ _ match-str]]
  (str/starts-with? match-str "["))

(def ^:private base-hits
  "The base-5345955 hit sets, resolved against this test ns's project root
   (the trifecta golden root), so the namespace loads from any JVM cwd."
  (edn/read-string
   (slurp (golden/anchor 'hive-carto.cartography.recipes.shipped-hits-test
                         "test/golden/hive-carto/recipe-base-hits.edn"))))

(deftest shipped-recipes-keep-base-hits
  (let [strict (reduce (fn [acc entry]
                         (update acc (keyword (base-name entry)) (fnil into [])
                                 (sites fixture entry)))
                       {}
                       shipped-entries)]
    (doseq [[recipe base] base-hits]
      (testing (name recipe)
        (is (= (set (remove vector-site? base)) (set (get strict recipe)))
            (pr-str (get strict recipe)))))))

(deftest reader-fn-twins-rewrite-fn-literals
  (testing "every #() twin suggests a #() rewrite of its fn literal site"
    (doseq [entry shipped-entries
            :when (str/ends-with? (:name entry) twin-suffix)]
      (let [hits (data-scan/scan-source fixture (data-scan/entry->spec entry))]
        (is (seq hits) (:name entry))
        (doseq [hit hits]
          (is (str/starts-with? (get-in hit [:suggestion :new-body]) "#(")
              (pr-str hit)))))))

(deftrifecta shipped-twin-scan data-scan/scan-source
  {:golden-path "test/golden/hive-carto/shipped-twin-scan.edn"
   :apply? true
   :xf #(mapv (juxt :line :col :old-body-str (comp :new-body :suggestion)) %)
   :cases (into (sorted-map)
                (map (fn [entry] [(keyword (:name entry))
                                  [fixture (data-scan/entry->spec entry)]]))
                (filter #(str/ends-with? (:name %) twin-suffix) shipped-entries))
   :gen (gen/tuple (gen/elements [fixture "(f #(System/currentTimeMillis))" "[]"])
                   (gen/elements (mapv data-scan/entry->spec shipped-entries)))
   :pred vector?
   :mutations [["no-hits" (fn [& _] [])]
               ["lenient" (fn [source spec]
                            (mapv (fn [hit] (assoc hit :old-body-str "[]"))
                                  (data-scan/scan-source source spec)))]]})
