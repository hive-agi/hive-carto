;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.read.schema-test
  "SCHEMA-AA-5 read surface: schemas-of resolves a qn to its :has-schema edges
   and projects the satellite payload. Slot IO is stubbed via with-redefs so the
   test is deterministic and touches no live KG."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.artisan.carto.read.schema :as rsch]
            [hive-carto.artisan.carto.read.resolve :as resolve]
            [hive-carto.artisan.carto.read.edge-helpers :as edges]))

;; One datalog result row: a vector holding the pulled edge map (mirrors
;; `:find (pull ?e …)` — each row is `[<pulled-map>]`).
(defn- row [head text subj to]
  [{:kg-edge/schema-head head :kg-edge/schema-text text
    :kg-edge/schema-subject subj :kg-edge/to to}])

(deftest schemas-of-projects-and-sorts-by-satellite-id
  (testing "each :has-schema edge -> {:head :text :subject}, ordered by :to"
    (with-redefs [resolve/resolve-qn-raw (fn [_qn _scope] {:entry-ids ["id-total"]})
                  resolve/resolve-scope  (fn [_] {:scopes ["hive-knowledge"]})
                  edges/carto-slot-query (fn [_q _in]
                                           ;; deliberately out of :to order
                                           [(row "=>" "(m/=> total …)" "x/total" "schema:x/total#1")
                                            (row "fdef" "(s/fdef total …)" "x/total" "schema:x/total#0")])]
      (let [out (rsch/schemas-of {:qn "x/total" :scope "hive-knowledge"})]
        (is (= 2 (count out)))
        (is (= ["fdef" "=>"] (mapv :head out)) "sorted by :to (#0 before #1)")
        (is (= "(s/fdef total …)" (:text (first out))))
        (is (= "x/total" (:subject (first out))))))))

(deftest schemas-of-empty-when-qn-has-no-entry
  (with-redefs [resolve/resolve-qn-raw (fn [_ _] {:entry-ids []})
                resolve/resolve-scope  (fn [_] {:scopes []})
                edges/carto-slot-query (fn [_ _] (throw (AssertionError. "must not query the slot for an unresolved qn")))]
    (is (= [] (rsch/schemas-of {:qn "no/thing" :scope "hive-knowledge"})))))

(deftest schemas-of-empty-when-no-schema-edges
  (with-redefs [resolve/resolve-qn-raw (fn [_ _] {:entry-ids ["id-x"]})
                resolve/resolve-scope  (fn [_] {:scopes ["hive-knowledge"]})
                edges/carto-slot-query (fn [_ _] [])]
    (is (= [] (rsch/schemas-of {:qn "x/plain" :scope "hive-knowledge"})))))

(deftest schemas-of-falls-back-to-unscoped-query
  (testing "when scope resolves to no bucket, the unscoped slot query is used"
    (let [used (atom nil)]
      (with-redefs [resolve/resolve-qn-raw (fn [_ _] {:entry-ids ["id-x"]})
                    resolve/resolve-scope  (fn [_] {:scopes []})
                    edges/carto-slot-query (fn [_q inputs] (reset! used inputs)
                                             [(row "=>" "(m/=> f …)" "x/f" "schema:x/f#0")])]
        (let [out (rsch/schemas-of {:qn "x/f" :scope nil})]
          (is (= 1 (count out)))
          (is (= 1 (count @used)) "unscoped query binds only the id list (no scope input)"))))))
