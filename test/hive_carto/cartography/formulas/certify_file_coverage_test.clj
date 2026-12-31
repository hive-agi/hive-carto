;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.formulas.certify-file-coverage-test
  "Greenfield file-only deltas remain visible to TestProfile coverage."
  (:require [clojure.test :refer [deftest is]]
            [hive-carto.artisan.carto.kernel.patch :as patch]
            [hive-carto.cartography.formulas.certify :as sut]))

(def ^:private profile
  {:required-facets #{:test/conformance :test/property}
   :min-generative-cases 200})

(def ^:private entry
  {:formula/id :test-greenfield
   :certify {:required-tier :structural
             :post-tier :generative
             :test-profile profile
             :on-shortfall :needs-review}})

(def ^:private delta
  {:ops [{:op :create-ns
          :slot :port
          :role :port
          :file "src/acme/port.clj"}]
   :obligation-audit {:allowed #{} :rejected #{}}})

(def ^:private create-patch
  (patch/carto-patch
   :patch/create-file
   {:file "src/acme/port.clj"
    :ns-form "(ns acme.port)"}))

(deftest file-only-change-cannot-pass-as-identity
  (let [out (sut/certify {:entry entry
                          :delta delta
                          :patch create-patch})]
    (is (false? (:identity? out)))
    (is (= #{"file:src/acme/port.clj"}
           (get-in out [:facet-coverage :changed-qns])))
    (is (= :needs-review (get-in out [:assessment :verdict])))
    (is (= :needs-review (get-in out [:certificate :verdict])))))
