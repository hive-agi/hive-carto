;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.test-support.law-property
  "A `:law` property type for hive-test's trifecta (registered through its open
   `emit-property` multimethod): the property is a LAW relating each generated
   input to the subject's output, `(law args result)`, not a predicate over the
   output alone. Spec keys: :property-type :law, :gen (a generator of argument
   vectors), :law (a 2-arity fn), :num-tests.

   `law-holds?` runs the same law as a quick-check, so a trifecta's mutation
   facet can judge each logic mutant by the law the property states."
  (:require [clojure.test.check :as tc]
            [clojure.test.check.properties :as prop]
            [hive-test.trifecta :as trifecta]))

(defmethod trifecta/emit-property :law
  [_ {:keys [gen num-tests] :as spec} {:keys [name var-sym]}]
  (let [p-name (symbol (str name "-property"))
        law    (get-in spec [:law] (:pred spec))]
    `(clojure.test.check.clojure-test/defspec ~p-name ~(or num-tests 200)
       (prop/for-all [args# ~gen]
         (~law args# (apply ~var-sym args#))))))

(defn law-holds?
  "True when `(law args (apply f args))` holds over `n` generated `args`."
  [n gen f law]
  (:pass? (tc/quick-check n (prop/for-all [args gen] (law args (apply f args))))))
