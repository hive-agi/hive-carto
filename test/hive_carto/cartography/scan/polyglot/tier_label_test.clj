;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.polyglot.tier-label-test
  "An indexing tier's `:label` is a definition KIND. Rows whose label is not in
   `tier-analyzer/label->kind` are dropped by the promoter; an answer where
   every row is dropped must say so in the scan warnings, and an answer
   labelled with kinds must promote with the tier's own addresses and lines.

   The answers below are the hive-shape-elm IndexAnswer for
   test/golden/elmmod as measured 2026-11-04: `name-labelled` before the tier
   fix, `kind-labelled` after it."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.lang.stub-tier :as stub]
            [hive-carto.cartography.scan.polyglot.pipeline :as pipeline]
            [hive-carto.cartography.scan.polyglot.ports :as ports]
            [hive-carto.cartography.scan.polyglot.tier-analyzer :as ta]))

(def ^:private decls
  [["Store/Store"      "Store"   "Store"      "Type"     13 16 "src/Store.elm"]
   ["Store/Outcome"    "Outcome" "Store"      "Type"     19 21 "src/Store.elm"]
   ["Store/empty"      "empty"   "Store"      "Function" 24 26 "src/Store.elm"]
   ["Store/save"       "save"    "Store"      "Function" 29 31 "src/Store.elm"]
   ["Store/get"        "get"     "Store"      "Function" 34 36 "src/Store.elm"]
   ["Store/size"       "size"    "Store"      "Function" 39 41 "src/Store.elm"]
   ["Store.Null/Null"  "Null"    "Store.Null" "Type"      7  9 "src/Store/Null.elm"]
   ["Store.Null/empty" "empty"   "Store.Null" "Function" 11 13 "src/Store/Null.elm"]
   ["Store.Null/save"  "save"    "Store.Null" "Function" 16 18 "src/Store/Null.elm"]
   ["Store.Null/get"   "get"     "Store.Null" "Function" 21 23 "src/Store/Null.elm"]])

(defn- answer
  [label-fn]
  {:root "/elmmod" :language :elm
   :nodes (mapv (fn [[id nm module kind line end file]]
                  {:id id :label (label-fn nm kind) :name nm :module module
                   :file file :line line :end-line end :exported true :test false
                   :name-line (inc line)})
                decls)
   :edges [{:from "Store.Null" :to "Store" :kind :import}]
   :errors []})

(def name-labelled (answer (fn [nm _] nm)))
(def kind-labelled (answer (fn [_ kind] kind)))

(defn- scan-of
  [ans]
  (pipeline/->scan
   (pipeline/analyze-project! (ta/analyzer (stub/indexing-tier :elm "elm" ans))
                              "/elmmod" {:universe-fn nil :member-roots []})))

(deftest an-answer-whose-every-label-is-dropped-says-so
  (let [a    (ta/analyzer (stub/indexing-tier :elm "elm" name-labelled))
        idx  (ports/-ensure-index! a "/elmmod" {})
        scan (scan-of name-labelled)]
    (is (= :absent (:status scan)) "no row carries a definition kind")
    (is (some #(str/includes? % "none labelled with a definition kind") (:warnings idx))
        "the ensure-index answer names the dropped labels")
    (is (some #(str/includes? % "labels seen: Null, Outcome, Store, empty") (:warnings scan))
        "the scan carries the reason instead of a bare :absent")))

(deftest a-kind-labelled-answer-promotes-with-the-tier-s-addresses
  (let [scan  (scan-of kind-labelled)
        by-qn (into {} (map (juxt :qn identity)) (mapcat :forms (:outlines scan)))]
    (is (= :ok (:status scan)))
    (is (empty? (:warnings scan)))
    (is (= 10 (count (:entries scan))))
    (testing "same name in two modules stays two forms"
      (is (contains? by-qn "Store/save"))
      (is (contains? by-qn "Store.Null/save"))
      (is (not= (:file (by-qn "Store/save")) (:file (by-qn "Store.Null/save")))))
    (testing "the line is the declaration's first line, signature included"
      (is (= 39 (:line (by-qn "Store/size"))))
      (is (= 41 (:end-line (by-qn "Store/size")))))
    (testing "kinds"
      (is (= :function (:kind (by-qn "Store/size"))))
      (is (= :type (:kind (by-qn "Store/Outcome")))))))

(deftest label-warning-is-nil-when-any-row-is-a-definition
  (is (nil? (ta/label-warning :elm kind-labelled)))
  (is (nil? (ta/label-warning :elm {:nodes []})))
  (is (string? (ta/label-warning :elm name-labelled))))

(deftest the-real-elm-tier-promotes-when-on-the-classpath
  ;; Runs only with hive-shape-elm on the classpath and its parse helper available.
  (let [tier-sym 'hive-shape-elm.descriptor/descriptor
        ->tier   (requiring-resolve 'hive-carto.cartography.lang.descriptor-tier/->tier)
        d        (try (some-> (requiring-resolve tier-sym) deref) (catch Throwable _ nil))
        t        (when d (->tier d))]
    (if-not (and t (ta/indexes? t))
      (is true "hive-shape-elm not on the classpath or its helper unavailable; not measured")
      (let [root  (.getAbsolutePath (java.io.File. "test/golden/cartography/elmmod"))
            scan  (pipeline/->scan
                   (pipeline/analyze-project! (ta/analyzer t) root
                                              {:universe-fn nil :member-roots []}))
            by-qn (into {} (map (juxt :qn identity)) (mapcat :forms (:outlines scan)))]
        (is (= :ok (:status scan)) (pr-str (:warnings scan)))
        (is (contains? by-qn "Store/save"))
        (is (contains? by-qn "Store.Null/save"))
        (is (= 39 (:line (by-qn "Store/size"))))))))
