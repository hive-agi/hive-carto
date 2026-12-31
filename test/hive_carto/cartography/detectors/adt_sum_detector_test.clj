;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.detectors.adt-sum-detector-test
  "The `:adt-sum` detector makes the adt-sum formula reachable from
   detection: closed case ladders come out as :adt-sum rows, each projecting
   through `row->adt-smell` to a smell the rule chain selects :adt-sum for.
   Open ladders (with a default) stay the :case-ladder detector's alone."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-carto.cartography.detectors.case-ladder :as cl]
            [hive-carto.cartography.detectors.core :as core]
            [hive-carto.cartography.formulas.all]
            [hive-carto.cartography.formulas.rules :as rules]
            [hive-test.trifecta :refer [deftrifecta]]))

(def ^:private closed-source
  (str "(defn describe\n  [evt]\n  (case (:type evt)\n"
       "    :created (str \"made \" (:id evt))\n"
       "    :deleted (str \"gone \" (:id evt))))"))

(def ^:private closed-3-source
  (str "(defn route\n  [m]\n  (case (:kind m)\n"
       "    :a 1\n    :b 2\n    :c 3))"))

(def ^:private open-source
  (str "(defn describe\n  [evt]\n  (case (:type evt)\n"
       "    :created \"made\"\n    :deleted \"gone\"\n    \"unknown\"))"))

(defn- row [qn source]
  (cl/source->row {:qn qn :file "src/acme/events.clj" :line 3 :source source}))

(def ^:private closed-row (row "acme.events/describe" closed-source))
(def ^:private closed-3-row (row "acme.events/route" closed-3-source))
(def ^:private open-row (row "acme.events/describe-open" open-source))

(defn- summary
  "The fields of an :adt-sum row the contract pins."
  [rows]
  (mapv (juxt :kind :qn :variant-keys :has-default?) rows))

(defn- all-closed-adt-rows?
  "Every output row is a closed :adt-sum row with a projecting smell."
  [rows]
  (and (vector? rows)
       (every? #(and (= :adt-sum (:kind %))
                     (false? (:has-default? %))
                     (some? (cl/row->adt-smell %)))
               rows)))

(deftrifecta closed-ladders-become-adt-rows cl/rows->adt-rows
  {:golden-path "test/golden/hive-carto/adt-sum-detector-rows.edn"
   :cases {:closed-only   [[closed-row]]
           :open-only     [[open-row]]
           :mixed         [[closed-row open-row closed-3-row]]
           :none          [[]]}
   :apply? true
   :xf summary
   :gen (gen/fmap vector (gen/vector (gen/elements [closed-row closed-3-row open-row]) 0 5))
   :pred all-closed-adt-rows?
   :mutations [["keep-open" (fn [rows] (mapv #(assoc % :kind :adt-sum) rows))]
               ["drop-all" (fn [_] [])]
               ["keep-kind" (fn [rows] (filterv #(false? (:has-default? %)) rows))]]})

(deftest an-adt-row-drives-the-rule-chain-to-adt-sum
  (let [[adt-row] (cl/rows->adt-rows [closed-row])
        sel       (rules/select (cl/row->adt-smell adt-row))]
    (is (= :adt-sum (:formula sel)))
    (is (= :adt-sum->adt-sum (:rule/id sel)))
    (is (= [:qn :file :line :reason :confidence]
           (filterv #(contains? adt-row %) [:qn :file :line :reason :confidence]))
        "canonical detector keys survive")))

(deftest the-adt-sum-detector-is-registered
  (testing "carto_detect can name it"
    (let [d (core/get-detector :adt-sum)]
      (is (some? d))
      (is (= #{"defn" "defn-"} (get-in d [:footprint :form-types]))))
    (is (some? (core/get-detector :case-ladder)) "the open-dispatch detector stays")))
