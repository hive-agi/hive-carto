;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.op-suite-test
  "CartoPatch operation contract suite.

   Local, Carto-specific harness:
   - golden: representative op projections and expectations stay stable
   - property: CartoPatch monoid/projection laws hold over generated patches
   - mutation: intentionally wrong subjects/checks are caught"
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-carto.artisan.carto.kernel.patch :as patch]
            [hive-carto.artisan.test-suite.op-suite :as suite]))

(defn- delete-form [qn]
  (patch/carto-patch :patch/delete-form {:qn qn}))

(defn- replace-form [qn body]
  (patch/carto-patch :patch/replace-form {:qn qn :new-body body}))

(defn- insert-form [file body]
  (patch/carto-patch :patch/insert-form {:file file :body body}))

(defn- add-require [file ns alias]
  (patch/carto-patch :patch/add-require {:file file :ns ns :as alias}))

(defn- remove-require [file ns]
  (patch/carto-patch :patch/remove-require {:file file :ns ns}))

(defn- create-file [file ns-form]
  (patch/carto-patch :patch/create-file {:file file :ns-form ns-form}))

(defn- alias-def [file name target-qn]
  (patch/carto-patch :patch/alias-def {:file file :name name :target-qn target-qn}))

(defn- insert-declare [file names]
  (patch/carto-patch :patch/insert-declare {:file file :names names}))

(def baseline-cases
  {:empty
   {:patch patch/empty-patch
    :should [[:ops/count 0]
             [:ops/variants []]
             [:files/exactly #{}]
             [:summary/includes {:ops 0 :deletes 0 :files-created 0}]]}

   :qn-delete
   {:patch (delete-form "demo.core/old-fn")
    :should [[:ops/count 1]
             [:ops/variants [:patch/delete-form]]
             [:ops/qns #{"demo.core/old-fn"}]
             [:files/includes "demo.core"]
             [:summary/includes {:ops 1 :deletes 1}]]}

   :file-replace
   {:patch (patch/carto-patch :patch/replace-form
                              {:qn "demo.core/f"
                               :file "src/demo/core.clj"
                               :new-body "(defn f [] :new)"})
    :should [[:ops/count 1]
             [:op/field 0 :qn "demo.core/f"]
             [:op/field 0 :file "src/demo/core.clj"]
             [:files/exactly #{"src/demo/core.clj"}]
             [:summary/includes {:ops 1 :replaces 1}]]}

   :insert-and-require
   {:patch (patch/concat-patch
            (insert-form "src/demo/core.clj" "(defn added [] :ok)")
            (add-require "src/demo/core.clj" "clojure.string" "str"))
    :should [[:ops/count 2]
             [:ops/variants [:patch/insert-form :patch/add-require]]
             [:files/exactly #{"src/demo/core.clj"}]
             [:summary/includes {:ops 2 :inserts 1 :requires-added 1}]]}

   :file-bootstrap
   {:patch (patch/concat-patch
            (create-file "src/demo/new.clj" "(ns demo.new)")
            (alias-def "src/demo/new.clj" "legacy-name" "demo.impl/new-name")
            (insert-declare "src/demo/new.clj" ["soon" "later"]))
    :should [[:ops/count 3]
             [:ops/variants [:patch/create-file :patch/alias-def :patch/insert-declare]]
             [:op/field 1 :target-qn "demo.impl/new-name"]
             [:op/field 2 :names ["soon" "later"]]
             [:summary/includes {:ops 3 :files-created 1 :alias-defs 1}]]}

   :mixed-refactor
   {:patch (patch/concat-patch
            patch/empty-patch
            (delete-form "demo.core/dead")
            (replace-form "demo.core/live" "(defn live [] :ok)")
            (remove-require "src/demo/core.clj" "demo.dead"))
    :should [[:ops/count 3]
             [:ops/variants [:patch/delete-form :patch/replace-form :patch/remove-require]]
             [:files/includes "demo.core"]
             [:files/includes "src/demo/core.clj"]
             [:files/excludes "demo.boundary"]
             [:summary/includes {:ops 3 :deletes 1 :replaces 1 :requires-removed 1}]]}})

(defn run-baseline-suite
  "One-arg subject for deftrifecta. Input is ignored by design: the baseline
   suite itself is the contract."
  [_]
  (suite/run-cases baseline-cases))

(defn- suite-result-ok?
  [results]
  (and (map? results)
       (seq results)
       (suite/all-ok? results)))

(deftrifecta carto-op-suite-contract
  hive-carto.artisan.carto.op-suite-test/run-baseline-suite
  {:golden-path   "test/golden/artisan/carto/op-suite.edn"
   :cases         {:baseline :baseline}
   :gen           (gen/return :baseline)
   :pred          suite-result-ok?
   :property-type :pred
   :num-tests     25
   :mutations
   [["returns-empty" (fn [_] {})]
    ["marks-failed"  (fn [_] (update-vals (run-baseline-suite :baseline)
                                          #(assoc % :ok? false)))]]})

(deftest declarative-checks-catch-bad-expectations
  (testing "wrong expected op count fails"
    (let [result (suite/run-case {:name :bad-count
                                  :patch (delete-form "demo.core/dead")
                                  :should [[:ops/count 99]]})]
      (is (false? (:ok? result)))
      (is (= [[:ops/count 99]]
             (mapv :clause (:failures result))))))
  (testing "forbidden touched file fails"
    (let [result (suite/run-case {:name :bad-file
                                  :patch (insert-form "src/demo/core.clj" "(def x 1)")
                                  :should [[:files/excludes "src/demo/core.clj"]]})]
      (is (false? (:ok? result)))
      (is (= [[:files/excludes "src/demo/core.clj"]]
             (mapv :clause (:failures result)))))))

(deftest patch-projection-exposes-database-tx-data
  (let [patch (patch/concat-patch
               (delete-form "demo.core/dead")
               (add-require "src/demo/core.clj" "clojure.string" "str"))
        projection (suite/project-patch patch)]
    (is (= [:patch/delete-form :patch/add-require]
           (mapv :carto.op/variant (:tx-data projection))))
    (is (= {:ok? true}
           (suite/check projection [:tx/field 0 :carto.op/qn "demo.core/dead"])))
    (is (= {:ok? true}
           (suite/check projection [:tx/field 1 :carto.op/ns "clojure.string"])))
    (is (= {:ok? true}
           (suite/check projection [:tx/field 1 :carto.op/as "str"])))))

(def ^:private gen-qn
  (gen/fmap (fn [[ns name]] (str "demo." ns "/" name))
            (gen/tuple (gen/elements ["core" "api" "impl"])
                       (gen/elements ["a" "b" "c"]))))

(def ^:private gen-file
  (gen/fmap (fn [stem] (str "src/demo/" stem ".clj"))
            (gen/elements ["core" "api" "impl"])))

(def ^:private gen-atomic-patch
  (gen/one-of
   [(gen/fmap delete-form gen-qn)
    (gen/fmap (fn [[qn body]] (replace-form qn body))
              (gen/tuple gen-qn (gen/elements ["(defn a [] 1)" "(defn b [] 2)"])))
    (gen/fmap (fn [[file body]] (insert-form file body))
              (gen/tuple gen-file (gen/elements ["(def x 1)" "(def y 2)"])))
    (gen/fmap (fn [[file ns]] (remove-require file ns))
              (gen/tuple gen-file (gen/elements ["demo.old" "demo.dead"])))]))

(def ^:private gen-patch
  (gen/recursive-gen
   (fn [inner]
     (gen/fmap (fn [patches] (apply patch/concat-patch patches))
               (gen/vector inner 0 4)))
   gen-atomic-patch))

(defspec concat-patch-identity-law 100
  (prop/for-all [p gen-patch]
    (and (= (patch/flatten-patch p)
            (patch/flatten-patch (patch/concat-patch patch/empty-patch p)))
         (= (patch/flatten-patch p)
            (patch/flatten-patch (patch/concat-patch p patch/empty-patch))))))

(defspec concat-patch-associative-law 100
  (prop/for-all [a gen-patch
                 b gen-patch
                 c gen-patch]
    (= (patch/flatten-patch (patch/concat-patch a (patch/concat-patch b c)))
       (patch/flatten-patch (patch/concat-patch (patch/concat-patch a b) c)))))

(defspec patch-projection-laws 100
  (prop/for-all [p gen-patch]
    (let [projection (suite/project-patch p)
          ops (patch/flatten-patch p)]
      (and (= (:count projection) (count ops))
           (= (:count projection) (get-in projection [:summary :ops]))
           (every? (:files projection)
                   (keep :file ops))))))