;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.contract-test
  "Contract provenance vocabulary — pure. No filesystem, no registry."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.artisan.action-algebra.contract :as contract]
            [malli.core :as m]))

(def fn-schema [:=> [:cat :int] :int])

(deftest declared-evidence-is-uncapped
  (testing "a hand-written contract discharges at full strength"
    (is (= :proof (contract/cap-tier :proof (contract/declared))))
    (is (= :malli (contract/cap-tier :malli (contract/declared))))
    (is (= :none (contract/cap-tier :none (contract/declared)))
        "capping never STRENGTHENS a tier")))

(deftest inferred-evidence-informs-but-cannot-discharge
  (testing "runtime inference is capped below the malli rung"
    (is (= :structural (contract/cap-tier :proof (contract/inferred-runtime 12 "w"))))
    (is (= :structural (contract/cap-tier :malli (contract/inferred-runtime 12 "w")))))
  (testing "static inference discharges nothing at all"
    (is (= :none (contract/cap-tier :proof (contract/inferred-static "destructuring")))))
  (testing "an unrecognised kind reads as the WEAKEST, never as declared"
    (is (= :none (contract/cap-tier :proof {:provenance/kind :something-new})))
    (is (= :none (contract/cap-tier :proof nil)))))

(deftest capping-records-what-capped-it
  (let [cert {:tier :malli :verdict :proven :obligations #{}
              :anchors #{"a/b"} :evidence {}}
        prov (contract/inferred-runtime 12 "w-1")
        out  (contract/cap-certificate cert prov)]
    (is (= :structural (:tier out)))
    (is (= :proven (:verdict out)) "the verdict is never altered, only the strength")
    (is (= prov (get-in out [:evidence :contract/provenance]))
        "a verdict must be traceable to the KIND of evidence behind it")))

(deftest weakest-evidence-decides
  (testing "a verdict is only as strong as the weakest contract it sampled"
    (is (= :inferred-static
           (:provenance/kind (contract/weakest [(contract/declared)
                                                (contract/inferred-runtime 99 "w")
                                                (contract/inferred-static "x")]))))
    (is (= :declared
           (:provenance/kind (contract/weakest [(contract/declared)]))))
    (is (nil? (contract/weakest []))
        "nothing sampled means nothing to cap"))
  (testing "deterministic on ties"
    (let [ps [(contract/inferred-runtime 5 "a") (contract/inferred-runtime 2 "b")]]
      (is (= (contract/weakest ps) (contract/weakest (reverse ps)))))))

(deftest declared-contracts-render-without-properties
  (is (= '(malli.core/=> foo [:=> [:cat :int] :int])
         (contract/contract-form "foo" fn-schema (contract/declared)))
      "a human-written contract carries no provenance noise"))

(deftest inferred-contracts-carry-their-provenance-into-the-schema
  (let [prov (contract/inferred-runtime 24 "w-abc")
        form (contract/contract-form "foo" fn-schema prov)
        schema (m/schema (nth form 2))]
    (is (= 'malli.core/=> (first form)))
    (is (= 'foo (second form)))
    (is (= prov (contract/provenance-of schema))
        "provenance survives the round trip through a real malli schema")))

(deftest a-schema-with-no-properties-reads-as-declared
  (is (= :declared (:provenance/kind (contract/provenance-of (m/schema fn-schema))))))

(deftest malformed-schemas-render-nothing
  (testing "refusal, not a fabricated contract"
    (is (nil? (contract/contract-form "foo" [:map] (contract/declared))))
    (is (nil? (contract/contract-text "foo" nil (contract/declared))))
    (is (nil? (contract/schema-parts [:=> :int])))))

(deftest argument-saturation-measures-what-a-contract-pins
  (testing "the fraction of argument positions that pin no input shape"
    (is (= 1.0 (contract/argument-saturation [:=> [:cat :any] :boolean])))
    (is (= 1.0 (contract/argument-saturation [:=> [:cat :any :any] :map])))
    (is (= 0.5 (contract/argument-saturation [:=> [:cat :any :string] :map])))
    (is (= 0.0 (contract/argument-saturation fn-schema))))
  (testing ":some is weak too — it excludes nil and nothing else"
    (is (= 1.0 (contract/argument-saturation [:=> [:cat :some] :boolean]))))
  (testing "a properties map on the :=> is tolerated, so an INFERRED contract
            is measured on the same footing as a declared one"
    (is (= 1.0 (contract/argument-saturation
                (contract/with-provenance [:=> [:cat :any] :boolean]
                  (contract/inferred-static "kondo"))))))
  (testing "a compiled malli Schema measures the same as its form"
    (is (= 1.0 (contract/argument-saturation (m/schema [:=> [:cat :any] :boolean]))))
    (is (= 0.0 (contract/argument-saturation (m/schema fn-schema))))))

(deftest an-unmeasurable-schema-is-never-reported-as-saturated
  (testing "nil, never a 1.0 — absence of a measurement is not a full one"
    (is (nil? (contract/argument-saturation nil)))
    (is (nil? (contract/argument-saturation [:map [:a :int]])))
    (is (nil? (contract/argument-saturation [:=> :int])))
    (is (nil? (contract/argument-saturation [:=> [:cat] :boolean]))))
  (testing "and none of them is saturated"
    (is (false? (contract/any-saturated? nil)))
    (is (false? (contract/any-saturated? [:map [:a :int]])))
    (testing "a zero-arity contract has no input to constrain, so it is not a stub"
      (is (false? (contract/any-saturated? [:=> [:cat] :boolean]))))))

(deftest a-saturated-contract-discharges-nothing
  (testing "shape caps the tier exactly as weak provenance does"
    (is (= :none (contract/cap-tier-by-shape :generative [:=> [:cat :any] :boolean])))
    (is (= :none (contract/cap-tier-by-shape :proof [:=> [:cat :any] :boolean]))))
  (testing "a pinned contract is left at the tier it earned"
    (is (= :generative (contract/cap-tier-by-shape :generative fn-schema)))
    (is (= :proof (contract/cap-tier-by-shape :proof fn-schema))))
  (testing "capping never STRENGTHENS a tier"
    (is (= :structural (contract/cap-tier-by-shape :structural fn-schema))))
  (testing "an unmeasurable schema leaves the tier untouched rather than
            silently capping it"
    (is (= :generative (contract/cap-tier-by-shape :generative [:map [:a :int]])))))

(deftest provenance-values-validate
  (is (contract/provenance? (contract/declared)))
  (is (contract/provenance? (contract/inferred-runtime 3 "w")))
  (is (contract/provenance? (contract/inferred-static "kondo")))
  (is (not (contract/provenance? {:provenance/kind :invented}))))

(deftest tier-caps-are-total-over-the-kinds
  (is (= contract/evidence-kinds (set (keys contract/max-discharge-tier)))))
