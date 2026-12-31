(ns hive-carto.candidate.verification-test
  "Cold proofs for preview verification projections."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.artisan.carto.kernel.patch :as patch]
            [hive-carto.candidate.fixtures :as fixtures]
            [hive-carto.candidate.verification :as verification]))

(def ^:private target (fixtures/sealed-world "e"))
(def ^:private other (fixtures/sealed-world "f"))

(deftest a-reproduced-world-completes-the-reprojection
  (let [receipt (verification/reprojection-receipt target target)]
    (is (= :complete (:reprojection/status receipt)))
    (is (not (contains? receipt :reprojection/owed)))
    (is (= (:world/basis-hash target)
           (:reprojection/world-basis-hash receipt)))))

(deftest a-world-that-does-not-reproduce-is-owed-and-says-what-diverged
  (let [receipt (verification/reprojection-receipt target other)]
    (is (= :owed (:reprojection/status receipt)))
    (is (= [:source :carto :basis] (:reprojection/owed receipt)))
    (testing "the receipt still reports the world it was CLAIMED of"
      (is (= (get-in target [:world/carto :snapshot/hash])
             (:reprojection/carto-hash receipt))))))

(deftest a-rung-that-did-not-run-abstains-and-never-reads-as-clean
  (let [evidence (verification/ladder-evidence
                  target
                  {:reports [{:key :structural :status :ok}
                             {:key :malli :status :skip}
                             {:key :tests :status :fail}]})]
    (is (= [:verified :abstain :refuted] (mapv :evidence/status evidence)))
    (is (every? #(= (:world/basis-hash target)
                    (:evidence/world-basis-hash %))
                evidence))))

(deftest refutation-dominates-every-other-rung
  (is (= :refuted (verification/evidence->path-status
                   [{:evidence/status :verified}
                    {:evidence/status :refuted}])))
  (is (= :verified (verification/evidence->path-status
                    [{:evidence/status :verified}
                     {:evidence/status :abstain}])))
  (testing "a ladder where nothing discharged abstains"
    (is (= :abstain (verification/evidence->path-status
                     [{:evidence/status :abstain}])))
    (is (= :abstain (verification/evidence->path-status [])))))

(deftest the-path-becomes-one-patch-in-edge-order
  (let [first-op (patch/carto-patch :patch/replace-form
                                    {:qn "demo/a" :new-body "(defn a [] 1)"})
        second-op (patch/carto-patch :patch/replace-form
                                     {:qn "demo/b" :new-body "(defn b [] 2)"})
        combined (verification/path-patch
                  {:path/edges [{:edge/patch first-op}
                                {:edge/patch second-op}]})]
    (is (= [first-op second-op] (patch/flatten-patch combined)))))

(deftest an-unbound-partition-is-never-measured
  (is (nil? (verification/evaluated-for [] "missing")))
  (let [result (verification/measured-objectives target nil {} {} {})]
    (is (= :verification/unbound-partition (:error result)))))
