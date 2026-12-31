;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.lang.descriptor-tier-index-test
  "The `:index` entry of a descriptor tier: resolved late, refused when
   absent, and a throw inside the tier is a refusal at the port."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-carto.cartography.lang.descriptor-tier :as dt]
            [hive-carto.cartography.lang.ports :as ports]
            [hive-carto.cartography.lang.tier :as tier]))

(defn fake-index
  [root opts]
  (if (:probe? opts)
    {:available? true}
    {:root root :language :fake :packages [] :nodes [] :edges [] :errors [] :stats {}}))

(defn throwing-index
  [_ _]
  (throw (ex-info "boom" {})))

(def ^:private base {:language :fake :extensions #{"fk"}})

(deftest the-index-entry-resolves-late-and-refuses-when-absent
  (let [t (dt/->tier (assoc base :index 'hive-carto.cartography.lang.descriptor-tier-index-test/fake-index))]
    (is (satisfies? ports/ILangIndex t))
    (is (= {:available? true} (ports/index-module t "/r" {:probe? true})))
    (is (= "/r" (:root (ports/index-module t "/r" {})))))
  (testing "an absent entry is a refusal shaped like every other"
    (let [t (dt/->tier base)]
      (is (satisfies? ports/ILangIndex t) "the role is claimed; the entry is refused")
      (is (= :entry-absent (:reason (ports/index-module t "/r" {:probe? true}))))))
  (testing "a throwing tier is a refusal, not an exception at the handler"
    (let [t (dt/->tier (assoc base :index 'hive-carto.cartography.lang.descriptor-tier-index-test/throwing-index))]
      (is (= :index-threw (:reason (ports/index-module t "/r" {})))))))

(deftest all-tiers-is-distinct-by-language-and-never-throws
  (let [ts (tier/all-tiers)]
    (println "descriptor-tier-index-test: all-tiers answers" (mapv ports/language ts))
    (is (vector? ts))
    (is (= (count ts) (count (distinct (map ports/language ts)))))
    (is (every? #(satisfies? ports/ILangDialect %) ts))))
