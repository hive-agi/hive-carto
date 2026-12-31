;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.read.schema-provenance-test
  "MALLIFY-PROVISIONAL: a satellite row says who
   wrote its contract, so a reader of `carto schema` tells a hand-written spine
   from a mallify-installed stub without parsing :text. Pure over pulled edge
   maps: no store, no scope."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.artisan.carto.read.schema :as schema]))

(def declared-text "(m/=> f [:=> [:cat :int] :int])")
(def inferred-text "(m/=> g [:=> {:provenance/kind :inferred-static} [:cat :any] :any])")

(defn- edge [text]
  {:kg-edge/schema-head "=>" :kg-edge/schema-text text :kg-edge/schema-subject "x/f"
   :kg-edge/file "src/x.clj" :kg-edge/line 3 :kg-edge/col 1})

(def ^:private row #'schema/satellite-row)

(deftest a-hand-written-contract-reads-declared-and-settled
  (let [r (row (edge declared-text))]
    (is (= :declared (:provenance r)))
    (is (not (contains? r :provisional?)))
    (is (= "src/x.clj" (:file r)) "coordinates still projected")))

(deftest an-inferred-contract-reads-provisional
  (let [r (row (edge inferred-text))]
    (is (= :inferred (:provenance r)))
    (is (true? (:provisional? r)))))

(deftest unreadable-text-gets-no-guessed-provenance
  (testing "nil and non-contract text carry no :provenance at all"
    (is (not (contains? (row (edge nil)) :provenance)))
    (is (not (contains? (row (edge "not a form (")) :provenance)))))

(deftest the-summary-speaks-the-density-vocabulary
  (let [rows [(row (edge declared-text)) (row (edge inferred-text)) (row (edge inferred-text))]
        s    (schema/provenance-summary rows)]
    (is (= 1 (:declared s)))
    (is (= 2 (:inferred s)))
    (is (re-find #"contract density :with-inferable\? true" (:hint s))))
  (testing "no inferred row, no hint"
    (is (= {:declared 1 :inferred 0}
           (schema/provenance-summary [(row (edge declared-text))])))))

(deftest the-read-and-the-density-report-share-one-classifier
  (testing "a mutant classifier that calls everything declared is caught"
    (is (= :inferred (schema/satellite-provenance inferred-text)))
    (is (= :declared (schema/satellite-provenance declared-text)))))
