(ns hive-carto.cartography.verify.model-check-test
  "The recife :model-check rung: an ORTHOGONAL verification facet that runs and
   records a verdict but never caps the linear strengthening ladder. Recife is
   resolved lazily (DIP), so these tests inject a :run-fn rather than boot TLC."
  (:require [clojure.test :refer [deftest is testing]]
            [malli.core :as m]
            [hive-carto.cartography.verify.port :as port]
            [hive-carto.cartography.verify.schema :as vschema]
            [hive-carto.cartography.verify.vocabulary :as vocab]
            [hive-carto.cartography.verify.model-check
             :refer [->ModelCheckVerifier]]))

;; a ModelSpec-shaped value; the injected run-fn ignores its contents.
(def spec-target {:model-spec {:init-state {} :components #{}}})

(deftest verifier-maps-recife-status-through
  (let [ok-fn   (fn [_] {:status :ok   :details {:distinct-states 42}})
        fail-fn (fn [_] {:status :fail :details {:counterexample {:length 3}}})
        skip-fn (fn [_] {:status :skip :details {:reason :recife-absent}})
        run     (fn [f target] (port/verify (->ModelCheckVerifier {:run-fn f}) target))]
    (testing "a passing model-check is :ok, carrying recife's details"
      (let [r (run ok-fn spec-target)]
        (is (= :ok (:status r)))
        (is (= 42 (get-in r [:details :distinct-states])))
        (is (= :model-check (:key r)))))
    (testing "a refuted property is :fail with the counterexample"
      (is (= :fail (:status (run fail-fn spec-target)))))
    (testing "recife's own :skip passes through"
      (is (= :skip (:status (run skip-fn spec-target)))))
    (testing "a target with no :model-spec skips (orthogonal — inapplicable)"
      (is (= :skip (:status (run ok-fn {:ns 'some.ns}))))
      (is (= :no-model-spec (get-in (run ok-fn {:ns 'some.ns}) [:details :reason]))))
    (testing "a throwing runner is caught, never propagated (:fail, not throw)"
      (is (= :fail (:status (run (fn [_] (throw (ex-info "boom" {}))) spec-target)))))
    (testing "no run-fn and recife absent -> :skip :dependency-missing"
      (is (= :dependency-missing
             (get-in (port/verify (->ModelCheckVerifier {}) spec-target)
                     [:details :reason]))))))

(deftest report-conforms-to-schema
  (let [r (port/verify (->ModelCheckVerifier {:run-fn (fn [_] {:status :ok :details {}})})
                       spec-target)]
    (is (m/validate vschema/VerifyReport r) (m/explain vschema/VerifyReport r))))

(deftest registered-as-orthogonal-tier
  (testing "requiring this ns self-registered :model-check as a VERIFIER key"
    (is (contains? (set (vocab/verifier-keys)) :model-check))
    (is (m/validate vschema/VerifierKey :model-check)))
  (testing "it is ORTHOGONAL — NOT in the contiguous strengthening ladder"
    (is (not (contains? (set (vocab/ladder-order)) :model-check))
        "a :model-check :skip must never cap the linear ladder / regress :proof"))
  (testing "it is NOT a certificate tier (rides in evidence, never as :tier)"
    (is (not (contains? (set (vocab/schema-tier-keys)) :model-check)))
    (is (not (m/validate vschema/Tier :model-check)))
    (is (nil? (get (vocab/schema-tier-rank) :model-check))))
  (testing "its rank sits between :generative and :proof (4.5) for the lattice"
    (is (= 4.5 (vocab/tier-rank :model-check)))))
