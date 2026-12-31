;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.candidate.hydration-trifecta-test
  "Golden, property and mutation verification for source hydration semantics."
  (:require [clojure.test.check.generators :as gen]
            [hive-carto.candidate.hydration :as hydration]
            [hive-dsl.result :as result]
            [hive-test.trifecta :refer [deftrifecta]]))

(def hydration-cases
  {:defn "(defn inc2 [x] (+ x 2))"
   :map "{:plain :data}"
   :multi "(def a 1)\n(def b 2)"
   :nil "nil"
   :reader "#?(:clj (def platform :clj) :cljs (def platform :cljs))"
   :unreadable "(defn broken ["})

(defn hydration-contract
  "Stable public projection of the parser railway; excludes runtime CST objects."
  [source]
  (let [parsed (hydration/source->data source)]
    (if (result/ok? parsed)
      (let [form (:ok parsed)]
        {:status :ok
         :source (:form/source form)
         :rendered (:form/rendered form)
         :sexpr (:form/sexpr form)})
      (merge {:status :error}
             (select-keys parsed [:error :outcome :reason :form-count])))))

(def hydration-contract-original hydration-contract)

(defn hydration-outcome?
  [outcome]
  (and (map? outcome)
       (case (:status outcome)
         :ok (and (= #{:status :source :rendered :sexpr} (set (keys outcome)))
                  (string? (:source outcome))
                  (= (:source outcome) (:rendered outcome)))
         :error (and (keyword? (:error outcome))
                     (keyword? (:outcome outcome)))
         false)))

(deftrifecta source-hydration
  hive-carto.candidate.hydration-trifecta-test/hydration-contract
  {:golden-path "test/golden/candidate/source-hydration.edn"
   :cases hydration-cases
   :gen (gen/elements (vec (vals hydration-cases)))
   :pred hydration-outcome?
   :num-tests 80
   :mutations
   [["nil-is-failure" (fn [_] nil)]
    ["everything-is-valid" (fn [source]
                              {:status :ok
                               :source source
                               :rendered source
                               :sexpr nil})]
    ["reader-conditional-is-canonical"
     (fn [source]
       (if (= source (:reader hydration-cases))
         {:status :ok
          :source source
          :rendered source
          :sexpr '(def platform :clj)}
         (hydration-contract-original source)))]]})
