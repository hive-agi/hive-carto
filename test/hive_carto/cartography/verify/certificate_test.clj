(ns hive-carto.cartography.verify.certificate-test
  "Trifecta for the certificate algebra.

   The property + mutation facet of the fold is SYNTHESIZED from the malli
   schemas by hive-schemas.test — no hand-written generator or oracle.

   Hand-written below only what a schema cannot state:
     - the monoid laws of `compose` (associativity + two-sided identity), which
       are the gate the whole PCCR functor hangs off
     - the tier chain order and the verdict dominance table
     - the `discharged?` gate (a certificate never passes above its tier)"
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.properties :as prop]
            [hive-schemas.test :as hst]
            [malli.core :as m]
            [malli.generator :as mg]
            [hive-carto.cartography.verify.schema :as vschema]
            [hive-carto.cartography.verify.certificate :as cert]))

(def gen-cert (mg/generator vschema/Certificate))

;; ============================================================================
;; Schema-synthesized — property + mutation from the malli schemas
;; ============================================================================

;; THEOREM: folding any sequence of certificates yields a schema-valid
;; certificate whose tier is the WEAKEST tier folded in and whose verdict is the
;; MOST SEVERE verdict folded in — i.e. the fold can never manufacture strength
;; it was not given. This is the anti-silent-upgrade theorem.
(hst/deftrifecta-from-schema certify-all-never-manufactures-strength
  hive-carto.cartography.verify.certificate/certify-all
  {:in       [:sequential {:gen/max 8} vschema/Certificate]
   :out      vschema/Certificate
   :rel      (fn [in out]
               (and
                ;; tier is the meet (weakest) over the inputs, :proof when empty
                (= (:tier out)
                   (reduce cert/meet-tier :proof (map :tier in)))
                ;; verdict is the most severe over the inputs, :proven when empty
                (= (:verdict out)
                   (reduce cert/combine-verdict :proven (map :verdict in)))
                ;; obligations/anchors accumulate — nothing is silently dropped
                (= (:obligations out) (reduce into #{} (map :obligations in)))
                (= (:anchors out) (reduce into #{} (map :anchors in)))
                ;; a single :refuted input poisons the whole fold
                (if (some #(= :refuted (:verdict %)) in)
                  (= :refuted (:verdict out))
                  true)))
   :mutation true
   :num-tests 300})

;; ============================================================================
;; The monoid laws — the gate PCCR's functor (certify ∘ concat = compose) needs
;; ============================================================================

(defspec compose-is-associative 300
  (prop/for-all [a gen-cert b gen-cert c gen-cert]
    (= (cert/compose (cert/compose a b) c)
       (cert/compose a (cert/compose b c)))))

(defspec compose-has-left-identity 300
  (prop/for-all [a gen-cert]
    (= a (cert/compose cert/identity-certificate a))))

(defspec compose-has-right-identity 300
  (prop/for-all [a gen-cert]
    (= a (cert/compose a cert/identity-certificate))))

(defspec compose-is-closed-over-certificate 300
  (prop/for-all [a gen-cert b gen-cert]
    (m/validate vschema/Certificate (cert/compose a b))))

;; A composite is never STRONGER than its weakest part — the loud-downgrade
;; invariant stated as an inequality.
(defspec compose-never-upgrades-tier 300
  (prop/for-all [a gen-cert b gen-cert]
    (let [{:keys [tier]} (cert/compose a b)]
      (<= (long (cert/tier-rank tier))
          (long (min (cert/tier-rank (:tier a))
                     (cert/tier-rank (:tier b))))))))

;; ============================================================================
;; Unit — the order/dominance tables (a schema cannot say WHICH is weaker)
;; ============================================================================

(deftest tier-chain-order
  (testing "the tier chain is totally ordered, weakest first"
    (is (= [:none :structural :malli :typed :generative :proof]
           (->> cert/tier-rank (sort-by val) (mapv key)))))
  (testing "meet takes the weaker tier, in either argument order"
    (is (= :structural (cert/meet-tier :structural :proof)))
    (is (= :structural (cert/meet-tier :proof :structural)))
    (is (= :none (cert/meet-tier :none :typed))))
  (testing "meet is idempotent"
    (doseq [t (keys cert/tier-rank)]
      (is (= t (cert/meet-tier t t))))))

(deftest verdict-dominance
  (testing ":refuted absorbs every other verdict"
    (doseq [v (keys cert/verdict-severity)]
      (is (= :refuted (cert/combine-verdict v :refuted)))
      (is (= :refuted (cert/combine-verdict :refuted v)))))
  (testing ":proven is the unit"
    (doseq [v (keys cert/verdict-severity)]
      (is (= v (cert/combine-verdict v :proven)))))
  (testing ":needs-review outranks :unknown — a human gate is not mere absence"
    (is (= :needs-review (cert/combine-verdict :unknown :needs-review)))))

(deftest discharged?-gate
  (testing "a proven certificate discharges its own tier and everything below"
    (let [c {:tier :typed :verdict :proven :obligations #{} :anchors #{} :evidence {}}]
      (is (cert/discharged? c :typed))
      (is (cert/discharged? c :structural))
      (is (not (cert/discharged? c :proof)))))
  (testing "a non-proven verdict never discharges, however high the tier"
    (doseq [v [:unknown :needs-review :refuted]]
      (is (not (cert/discharged? {:tier :proof :verdict v :obligations #{}
                                  :anchors #{} :evidence {}}
                                 :structural))))))
