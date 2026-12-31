;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.formulas.test-profile-test
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.formulas.test-profile :as profile]
            [malli.core :as m]))

(def ^:private strict-profile
  {:required-facets #{:test/contract :test/relation :test/mutation}
   :min-generative-cases 200})

(def ^:private complete-coverage
  {:changed-qns #{"acme.orders/submit" "acme.orders/validate"}
   :statuses {:test/contract :ok :test/relation :ok :test/mutation :ok}
   :covered-by {:test/contract #{"acme.orders/submit" "acme.orders/validate"}
                :test/relation #{"acme.orders/submit" "acme.orders/validate"}
                :test/mutation #{"acme.orders/submit" "acme.orders/validate"}}
   :generative-cases 200})

(deftest value-object-teeth
  (testing "both value objects are closed and waiver reasons are nonblank"
    (is (m/validate profile/TestProfile strict-profile))
    (is (m/validate profile/FacetCoverage complete-coverage))
    (is (not (m/validate profile/TestProfile
                         (assoc strict-profile :extra true))))
    (is (not (m/validate profile/FacetCoverage
                         (assoc complete-coverage :extra true))))
    (is (not (m/validate profile/TestProfile
                         (assoc strict-profile :waivers {:test/relation "  "}))))))

(deftest complete-evidence-is-proven
  (is (= {:complete? true
          :identity-eligible? false
          :verdict :proven
          :missing-facets #{}
          :skipped-facets #{}
          :failed-facets #{}
          :waived-facets #{}
          :under-run? false
          :uncovered-by-facet {}
          :uncovered-qns #{}}
         (profile/assess strict-profile complete-coverage))))

(deftest required-facet-shortfalls-need-review
  (testing "absent required facet"
    (let [actual (profile/assess
                  strict-profile
                  (-> complete-coverage
                      (update :statuses dissoc :test/relation)
                      (update :covered-by dissoc :test/relation)))]
      (is (= :needs-review (:verdict actual)))
      (is (= #{:test/relation} (:missing-facets actual)))))
  (testing "skipped required facet"
    (let [actual (profile/assess
                  strict-profile
                  (assoc-in complete-coverage [:statuses :test/mutation] :skip))]
      (is (= :needs-review (:verdict actual)))
      (is (= #{:test/mutation} (:skipped-facets actual))))))

(deftest failed-evidence-refutes
  (let [actual (profile/assess
                strict-profile
                (assoc-in complete-coverage [:statuses :test/contract] :fail))]
    (is (= :refuted (:verdict actual)))
    (is (= #{:test/contract} (:failed-facets actual)))
    (is (false? (:complete? actual)))))

(deftest quantitative-and-qualified-name-coverage-have-teeth
  (testing "one case below the declared minimum"
    (let [actual (profile/assess strict-profile
                                 (assoc complete-coverage :generative-cases 199))]
      (is (= :needs-review (:verdict actual)))
      (is (true? (:under-run? actual)))))
  (testing "every successful required facet covers every changed qn"
    (let [actual (profile/assess
                  strict-profile
                  (assoc-in complete-coverage
                            [:covered-by :test/relation]
                            #{"acme.orders/submit"}))]
      (is (= :needs-review (:verdict actual)))
      (is (= {:test/relation #{"acme.orders/validate"}}
             (:uncovered-by-facet actual)))
      (is (= #{"acme.orders/validate"} (:uncovered-qns actual))))))

(deftest waiver-is-documented-human-gate
  (let [p (assoc strict-profile :waivers {:test/relation "host API has no pure model"})
        coverage (-> complete-coverage
                     (update :statuses dissoc :test/relation)
                     (update :covered-by dissoc :test/relation))
        actual (profile/assess p coverage)]
    (is (m/validate profile/TestProfile p))
    (is (= #{} (:missing-facets actual)))
    (is (= #{:test/relation} (:waived-facets actual)))
    (is (= :needs-review (:verdict actual)))
    (is (false? (:complete? actual)))))

(deftest zero-change-is-identity-eligible
  (let [actual (profile/assess
                strict-profile
                {:changed-qns #{}
                 :statuses {:test/contract :fail}
                 :covered-by {}
                 :generative-cases 0})]
    (is (true? (:complete? actual)))
    (is (true? (:identity-eligible? actual)))
    (is (= :proven (:verdict actual)))
    (is (= #{} (:failed-facets actual)))))
