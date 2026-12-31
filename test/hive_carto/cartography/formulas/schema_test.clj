;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.formulas.schema-test
  "Registry contribution, generate/validate roundtrip, closedness, and
   delta-op dispatch for the :hive.formula/* value objects."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.formulas.schema :as fschema]
            [hive-spi.schema.registry :as reg]
            [malli.core :as m]
            [malli.generator :as mg]))

(deftest registered-keys-resolve
  (doseq [k fschema/registered-keys]
    (is (some? (reg/schema k)) (str k " must compile against the hive registry"))))

(def ^:private roundtrip-keys
  [:hive.formula/req-spec
   :hive.formula/form-gen
   :hive.formula/ns-spec
   :hive.formula/blueprint
   :hive.formula/test-profile
   :hive.formula/facet-coverage
   :hive.formula/certify
   :hive.formula/op.create-ns
   :hive.formula/op.noop
   :hive.formula/op.add-require
   :hive.formula/delta-op
   :hive.formula/delta
   :hive.formula/entry
   :hive.formula/dip-port-params])

(deftest generate-validate-roundtrip
  (doseq [k roundtrip-keys
          seed (range 5)]
    (let [s (reg/schema k)
          v (mg/generate s {:seed seed :size 6})]
      (is (m/validate s v) (str k " seed " seed " -> " (pr-str v))))))

(deftest closed-schemas-reject-extra-keys
  (doseq [k [:hive.formula/entry
             :hive.formula/delta
             :hive.formula/test-profile
             :hive.formula/facet-coverage]]
    (let [s (reg/schema k)
          v (mg/generate s {:seed 0 :size 6})]
      (is (m/validate s v) (str k " generated value must validate"))
      (is (not (m/validate s (assoc v :extra-key 1)))
          (str k " must reject an extra key (closed map)")))))

(deftest delta-op-dispatch
  (let [s (reg/schema :hive.formula/delta-op)]
    (testing ":create-ns missing :source is invalid"
      (is (not (m/validate s {:op :create-ns
                              :slot :port
                              :role :port
                              :ns "acme.time.port"
                              :file "src/acme/time/port.clj"
                              :requires []}))))
    (testing ":noop with only :op/:slot/:reason is valid"
      (is (m/validate s {:op :noop :slot :port :reason :already-exists})))))
