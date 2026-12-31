;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.candidate.contract-cap-test
  "Admission under capped evidence: inferred contracts may INFORM a verdict but
   may never DISCHARGE one."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.artisan.action-algebra.contract :as contract]
            [hive-carto.candidate.certified-action :as certified]
            [hive-carto.candidate.fixtures :as fixtures]
            [hive-dsl.result :as r]))

(def source-world (fixtures/sealed-world "a"))
(def target-world (fixtures/sealed-world "b"))

(def proven-malli
  {:tier :malli
   :verdict :proven
   :obligations #{}
   :anchors #{"demo/f"}
   :evidence {:statuses {:malli :ok}}})

(def plan-verdict
  {:action {:adt/type :Action :adt/variant :action/make-pure :qn "demo/f"}
   :law {:ok? true :violations [] :blocking []}
   :patch {:adt/type :CartoPatch :adt/variant :patch/replace-form
           :qn "demo/f" :new-body "(defn f [] :pure)"}
   :patch-status :compiled
   :consequence {:executable? true :op-count 1 :files-touched #{"demo.clj"}}
   :reversible? true})

(defn- admit [provenance required-tier]
  (certified/admit {:plan-result (r/ok plan-verdict)
                    :certificate proven-malli
                    :behavior {:verdict :verified :required? true}
                    :required-tier required-tier
                    :source-world source-world
                    :target-world target-world
                    :evidence-provenance provenance}))

(deftest declared-evidence-admits-at-full-strength
  (let [res (admit (contract/declared) :malli)]
    (is (r/ok? res) (pr-str res))
    (is (= :malli (get-in res [:ok :edge/certificate :tier])))))

(deftest absent-provenance-changes-nothing
  (testing "the cap is opt-in: an unstated evidence kind leaves the certificate alone"
    (let [res (admit nil :malli)]
      (is (r/ok? res) (pr-str res))
      (is (= :malli (get-in res [:ok :edge/certificate :tier])))
      (is (nil? (get-in res [:ok :edge/certificate :evidence :contract/provenance]))))))

(deftest inferred-evidence-is-refused-at-the-tier-it-cannot-reach
  (testing "a shortfall is REFUSED, never silently downgraded"
    (let [res (admit (contract/inferred-runtime 24 "w") :malli)]
      (is (r/err? res))
      (is (= :certified-action/tier-shortfall (:error res)))
      (is (= :structural (:actual-tier res))
          "the capped tier is reported, so the refusal explains itself")
      (is (= :inferred-runtime (get-in res [:evidence-provenance :provenance/kind]))))))

(deftest inferred-evidence-still-admits-what-it-can-honestly-carry
  (testing "capping is a gain over total abstention"
    (let [res (admit (contract/inferred-runtime 24 "w") :structural)]
      (is (r/ok? res) (pr-str res))
      (is (= :structural (get-in res [:ok :edge/certificate :tier])))
      (is (= :inferred-runtime
             (get-in res [:ok :edge/certificate :evidence
                          :contract/provenance :provenance/kind]))
          "the admitted edge carries the kind of evidence behind it"))))

(deftest statically-inferred-evidence-discharges-nothing
  (let [res (admit (contract/inferred-static "destructuring") :structural)]
    (is (r/err? res))
    (is (= :certified-action/tier-shortfall (:error res)))
    (is (= :none (:actual-tier res)))))
