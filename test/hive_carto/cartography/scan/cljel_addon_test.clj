;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.cljel-addon-test
  "IAddon lifecycle contract for the cljel analysis addon: id/capabilities,
   idempotent initialize!, health reflecting init state + analyzer classpath
   presence, and the current-source/set-source! seam the collectors consult."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-addon.protocol :as proto]
            [hive-carto.cartography.scan.cljel-addon :as addon]
            [hive-carto.cartography.scan.ports :as ports]))

(deftest addon-lifecycle-contract
  (let [a (addon/make-addon)]
    (testing "identity + capabilities"
      (is (= "hive.knowledge.cljel" (proto/addon-id a)))
      (is (= :native (proto/addon-type a)))
      (is (contains? (proto/capabilities a) :cartography)))
    (testing "health :down before init"
      (is (= :down (:status (proto/health a)))))
    (testing "initialize! succeeds then reports already-initialized"
      (is (:success? (proto/initialize! a {})))
      (is (:already-initialized? (proto/initialize! a {}))))
    (testing "health :ok after init, analyzer presence is a boolean"
      (let [h (proto/health a)]
        (is (= :ok (:status h)))
        (is (boolean? (get-in h [:details :analyzer-on-classpath?])))))
    (testing "shutdown! returns health to :down"
      (proto/shutdown! a)
      (is (= :down (:status (proto/health a)))))))

(deftest source-seam
  (testing "current-source defaults to the analyzer bridge and honors set-source!"
    (let [default (addon/current-source)
          fake    (reify ports/ICljelAnalysisSource
                    (-analyze-cljel [_ _] {:call-graph [] :proto-graph {:impls []}}))]
      (is (satisfies? ports/ICljelAnalysisSource default))
      (try
        (addon/set-source! fake)
        (is (identical? fake (addon/current-source)))
        (finally
          (addon/set-source! nil)))
      (is (satisfies? ports/ICljelAnalysisSource (addon/current-source))))))