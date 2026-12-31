;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.test-suite.op-suite
  "Small test DSL for CartoPatch operation contracts.

   This is deliberately local to hive-carto: CartoPatch knows about qn,
   file, target, and summary semantics that are not yet generic hive-test
   concepts. If this style repeats, extract the pure contract runner later."
  (:require [clojure.set :as set]
            [hive-carto.artisan.carto.kernel.patch :as patch]))

(def ^:private projected-op-keys
  [:adt/variant :qn :file :target :new-body :body :after :ns-form :ns :as :name
   :target-qn :visibility :anchor-before :names :after-ns?])

(defn project-op
  "Stable op projection for golden tests. Drops ADT internals not part of the
   Carto op contract surface."
  [op]
  (into (sorted-map)
        (keep (fn [k]
                (when-some [v (get op k)]
                  [k v])))
        projected-op-keys))

(defn project-patch
  "Project a CartoPatch into data useful for golden/property checks."
  [carto-patch]
  (let [ops (patch/flatten-patch carto-patch)]
    {:ops      (mapv project-op ops)
     :tx-data  (patch/patch->tx-data carto-patch)
     :variants (mapv :adt/variant ops)
     :count    (patch/patch-count carto-patch)
     :files    (patch/patch-files carto-patch)
     :summary  (patch/patch-summary carto-patch)}))

(defmulti check
  "Declarative Carto op checks.

   Clause examples:
     [:ops/count 2]
     [:ops/variants [:patch/delete-form :patch/insert-form]]
     [:files/includes \"src/a.clj\"]
     [:files/excludes \"a.boundary\"]
     [:summary/includes {:ops 2 :deletes 1}]
     [:op/field 0 :qn \"a.core/f\"]"
  (fn [_projection clause] (first clause)))

(defn- ok [] {:ok? true})

(defn- fail [clause expected actual]
  {:ok? false :clause clause :expected expected :actual actual})

(defmethod check :ops/count
  [projection clause]
  (let [[_ expected] clause
        actual (:count projection)]
    (if (= expected actual) (ok) (fail clause expected actual))))

(defmethod check :ops/variants
  [projection clause]
  (let [[_ expected] clause
        actual (:variants projection)]
    (if (= expected actual) (ok) (fail clause expected actual))))

(defmethod check :files/includes
  [projection clause]
  (let [[_ expected] clause
        actual (:files projection)]
    (if (contains? actual expected) (ok) (fail clause expected actual))))

(defmethod check :files/excludes
  [projection clause]
  (let [[_ expected] clause
        actual (:files projection)]
    (if (not (contains? actual expected)) (ok) (fail clause expected actual))))

(defmethod check :files/exactly
  [projection clause]
  (let [[_ expected] clause
        expected (set expected)
        actual (:files projection)]
    (if (= expected actual) (ok) (fail clause expected actual))))

(defmethod check :summary/includes
  [projection clause]
  (let [[_ expected] clause
        actual (select-keys (:summary projection) (keys expected))]
    (if (= expected actual) (ok) (fail clause expected actual))))

(defmethod check :op/field
  [projection clause]
  (let [[_ idx k expected] clause
        actual (get-in projection [:ops idx k])]
    (if (= expected actual) (ok) (fail clause expected actual))))

(defmethod check :op/has-field
  [projection clause]
  (let [[_ idx k] clause
        op (get-in projection [:ops idx])]
    (if (contains? op k) (ok) (fail clause k op))))

(defmethod check :ops/qns
  [projection clause]
  (let [[_ expected] clause
        expected (set expected)
        actual (into #{} (keep :qn) (:ops projection))]
    (if (= expected actual) (ok) (fail clause expected actual))))

(defmethod check :ops/disjoint-files
  [projection clause]
  (let [[_ forbidden] clause
        forbidden (set forbidden)
        actual (:files projection)
        overlap (set/intersection forbidden actual)]
    (if (empty? overlap) (ok) (fail clause #{} overlap))))

(defmethod check :default
  [_projection clause]
  (fail clause :known-check (first clause)))

(defmethod check :tx/variants
  [projection clause]
  (let [[_ expected] clause
        actual (mapv :carto.op/variant (:tx-data projection))]
    (if (= expected actual) (ok) (fail clause expected actual))))

(defmethod check :tx/field
  [projection clause]
  (let [[_ idx k expected] clause
        actual (get-in projection [:tx-data idx k])]
    (if (= expected actual) (ok) (fail clause expected actual))))

(defn run-case
  "Run one op case. A case is {:name kw :patch CartoPatch :should [clauses]}."
  [{:keys [name patch should]}]
  (let [projection (project-patch patch)
        failures (into []
                       (keep (fn [clause]
                               (let [result (check projection clause)]
                                 (when-not (:ok? result) result))))
                       should)]
    {:name       name
     :ok?        (empty? failures)
     :failures   failures
     :projection projection}))

(defn run-cases
  "Run cases in map insertion order, returning a stable name-keyed map."
  [cases]
  (into (sorted-map)
        (map (fn [[name case]]
               [name (run-case (assoc case :name name))]))
        cases))

(defn all-ok?
  [results]
  (every? (comp :ok? val) results))