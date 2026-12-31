;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.patch-db-test
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.artisan.carto.kernel.patch :as patch]
            [hive-carto.artisan.carto.kernel.patch-db :as patch-db]
            [clojure.string :as str]))

(defn- delete-form [qn]
  (patch/carto-patch :patch/delete-form {:qn qn}))

(defn- replace-form [qn file body]
  (patch/carto-patch :patch/replace-form {:qn qn :file file :new-body body}))

(defn- add-require [file ns alias]
  (patch/carto-patch :patch/add-require {:file file :ns ns :as alias}))

(deftest patch-db-selects-ops-by-database-attrs
  (let [db (patch-db/patch-db
            (patch/concat-patch
             (delete-form "demo.core/dead")
             (replace-form "demo.core/live" "src/demo/core.clj" "(defn live [] :ok)")
             (add-require "src/demo/core.clj" "clojure.string" "str")))]
    (testing "exact keyword selectors are treated as values, not IFn predicates"
      (is (= [:patch/add-require]
             (mapv :carto.op/variant
                   (patch-db/select-ops db {:carto.op/variant :patch/add-require})))))
    (testing "set selectors express alternatives"
      (is (= [:patch/delete-form :patch/replace-form]
             (mapv :carto.op/variant
                   (patch-db/select-ops db {:carto.op/variant #{:patch/delete-form
                                                                 :patch/replace-form}})))))
    (testing "predicate selectors remain available for computed filters"
      (is (= ["demo.core/dead" "demo.core/live"]
             (mapv :carto.op/qn
                   (patch-db/select-ops db {:carto.op/qn #(clojure.string/starts-with? % "demo.core/")})))))))

(deftest patch-db-exposes-read-model-indexes
  (let [db (patch-db/patch-db
            (patch/concat-patch
             (delete-form "demo.core/dead")
             (replace-form "demo.core/live" "src/demo/core.clj" "(defn live [] :ok)")
             (add-require "src/demo/core.clj" "clojure.string" "str")))
        add-requires (patch-db/ops-of-variant db :patch/add-require)]
    (is (= 3 (count (patch-db/tx-data db))))
    (is (= ["clojure.string"] (mapv :carto.op/ns add-requires)))
    (is (= #{"src/demo/core.clj"} (patch-db/touched-files db)))
    (is (= #{"demo.core/dead" "demo.core/live"} (patch-db/touched-qns db)))))
