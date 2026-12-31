;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.recipes.param-object-scan-facets-test
  "hive-test facets for the parameter-object finder `recipes.param-object-scan`:
   a trifecta over the pure leading-group extractor, a property over every
   scanned hit, and a golden over a fixed corpus. `param-object-scan-test`
   keeps the hand-written classification cases."
  (:require [clojure.test :refer [deftest is]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [clojure.test.check.clojure-test :refer [defspec]]
            [hive-test.golden :refer [deftest-golden]]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-carto.cartography.recipes.param-object-scan :as pos]))

(def ^:private gen-param
  (gen/elements '[a b c d e _ & x/y [p q] {:keys [k]}]))

(def ^:private gen-params (gen/vector gen-param 0 7))

(deftrifecta group-prefix-is-the-leading-simple-run
  hive-carto.cartography.recipes.param-object-scan/group-prefix
  {:golden-path "test/golden/carto/param-object-group-prefix.edn"
   :cases {:all-simple ['[a b c d]]
           :stops-at-destructure ['[a b [c] d]]
           :stops-at-underscore ['[_ a b]]
           :empty [[]]}
   :apply? true
   :gen (gen/fmap vector gen-params)
   :pred (fn [out] (and (vector? out) (every? pos/simple-param? out)))
   :num-tests 300
   :mutations [["take-all" (fn [ps] (vec ps))]
               ["drop-first" (fn [ps] (vec (rest (take-while pos/simple-param? ps))))]]})

;; PROPERTY: the prefix is a prefix of the params, and the element right after
;; it (when any) is not a simple param.
(defspec group-prefix-is-maximal 300
  (prop/for-all [ps gen-params]
    (let [g (pos/group-prefix ps)
          n (count g)]
      (and (= g (vec (take n ps)))
           (or (= n (count ps)) (not (pos/simple-param? (nth ps n))))))))

(def ^:private corpus
  "(ns x)
   (defn f [a b c d] (g a b c d))
   (defn h [x] x)
   (defn k [a b c d e] {:a a :b b :c c :d d :e e})
   (defn m ([a b c d] (n a b c d)) ([a] a))
   (defn- p [a b c d & more] (q a b c d))")

(deftest-golden scan-source-on-a-fixed-corpus
  "test/golden/carto/param-object-scan-corpus.edn"
  (mapv (fn [h] {:fn (:enclosing-fn h)
                 :kind (get-in h [:classification :kind])
                 :suggests? (some? (get-in h [:suggestion :new-body]))})
        (pos/scan-source corpus)))

(deftest scanned-hits-are-defn-forms
  (doseq [h (pos/scan-source corpus)]
    (is (.startsWith ^String (:old-body-str h) "(defn"))
    (is (<= 0.0 (get-in h [:suggestion :confidence]) 1.0))))
