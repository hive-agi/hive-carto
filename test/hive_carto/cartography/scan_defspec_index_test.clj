;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan-defspec-index-test
  "Regressions (an earlier bug report and
   20260722144917-4a024483): carto must index clojure.test.check `defspec`,
   `deftest-mutations`, and any simple def*-macro so they are addressable
   by read-form / write-form / delete-form / insert-form / refactor-tx.

   Exercises carto's real scan path: adapters/get-outline (the injected
   IOutlineProvider over hive-knowledge.structural.core/outline) feeding
   collect/forms->entries. The pre-fix parser classified defspec as
   {:type :other :name nil}, so collect skipped it and no snippet entry
   was produced. When the outline provider is unavailable (cold deps.edn
   without hive-knowledge) the assertion path is skipped."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-carto.cartography.scan.adapters :as adapters]
            [hive-carto.cartography.scan.collect :as collect]
            [hive-shape.fs.ops :as file-ops]))

(def ^:private defspec-source
  (str "(ns my.prop-test)\n\n"
       "(def gen-thing 1)\n\n"
       "(defspec round-trips 50 (prop/for-all [x gen-thing] true))\n\n"
       "(deftest-mutations mutates-round-trip {:num-tests 10} true)\n\n"
       "(deftest a-unit-test (is true))\n\n"
       "(s/def ::parcela int?)\n"))

(defn- temp-clj-file
  [content]
  (let [f (doto (java.io.File/createTempFile "scan-defspec-" ".clj")
            .deleteOnExit)]
    (spit f content)
    (.getAbsolutePath f)))

(deftest defspec-is-indexed-through-carto-scan-path
  (let [path    (temp-clj-file defspec-source)
        outline (adapters/get-outline path)]
    (if (nil? outline)
      (println "SKIP defspec-is-indexed-through-carto-scan-path:"
               "hive-knowledge.structural.core/outline unavailable"
               "(cold deps.edn without hive-knowledge)")
      (let [ns-name (:ns outline)
            entries (collect/forms->entries (:forms outline) path ns-name)]
        (testing "the defspec produces a qn-addressable snippet entry"
          (let [entry (get entries (str ns-name "/round-trips"))]
            (is (some? entry)
                "defspec must be indexed (was skipped pre-fix: nil name)")
            (is (contains? (set (:tags entry)) "form:defspec")
                "defspec entry must carry its form-type tag")
            (is (contains? (set (:tags entry)) "name:round-trips"))))
        (testing "deftest-mutations is indexed under its name argument"
          (let [entry (get entries (str ns-name "/mutates-round-trip"))]
            (is (some? entry))
            (is (contains? (set (:tags entry)) "form:deftest-mutations"))
            (is (contains? (set (:tags entry)) "name:mutates-round-trip"))))
        (testing "sibling deftest / def / keyword-spec still index"
          (is (some? (get entries (str ns-name "/a-unit-test"))))
          (is (some? (get entries (str ns-name "/gen-thing"))))
          (is (some? (get entries (str ns-name "/parcela")))
              "namespaced s/def keeps its keyword-name projection"))))))

(deftest deftest-mutations-qn-addresses-single-file-form-ops
  (let [path        (temp-clj-file defspec-source)
        qn          "my.prop-test/mutates-round-trip"
        original    "(deftest-mutations mutates-round-trip {:num-tests 10} true)"
        replacement "(deftest-mutations mutates-round-trip {:num-tests 20} true)"
        inserted    "(deftest inserted (is true))"
        write       (file-ops/write-form-file
                     {:file path :qn qn :new-body replacement :preview? true})
        delete      (file-ops/delete-form-file
                     {:file path :qn qn :preview? true})
        insert      (file-ops/insert-form-file
                     {:file path :new-body inserted :after qn :preview? true})]
    (testing "write-form resolves the full qn"
      (is (:ok write))
      (is (= qn (:qn write)))
      (is (= original (:old-form-str write)))
      (is (= replacement (:new-form-str write))))
    (testing "delete-form resolves the full qn and preserves classification"
      (is (:ok delete))
      (is (= qn (:qn delete)))
      (is (= :deftest-mutations (:type delete)))
      (is (= "mutates-round-trip" (:name delete))))
    (testing "insert-form accepts the full qn as its anchor"
      (is (:ok insert))
      (is (= inserted (:new-form-str insert)))
      (is (< (.indexOf ^String (:new-content insert) original)
             (.indexOf ^String (:new-content insert) inserted))))
    (testing "all previews leave the source untouched"
      (is (= defspec-source (slurp path))))))
