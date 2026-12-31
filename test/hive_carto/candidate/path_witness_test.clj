(ns hive-carto.candidate.path-witness-test
  "A chain is only as strong as its weakest edge, and an edge that discharged
   nothing is the weakest thing there is.

   Every test here fixes the direction of the bottom: `:unknown` must sit BELOW
   every tier, so an empty chain, an absent certificate and an unreadable
   comparison all refuse rather than pass."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.candidate.path-witness :as path-witness]
            [hive-carto.cartography.verify.certificate :as certificate]))

(defn- edge
  [tier verdict]
  {:edge/certificate {:tier tier
                      :verdict verdict
                      :obligations #{}
                      :anchors #{}
                      :evidence {}}})

(defn- proven [tier] (edge tier :proven))

(deftest an-empty-chain-composes-to-unknown-not-to-the-top-tier
  (is (= :unknown (path-witness/compose-tier [])))
  (is (= :unknown (path-witness/compose-tier nil)))
  (testing "the certificate monoid's unit is exactly the trap being avoided"
    (is (= :proof (:tier (certificate/certify-all [])))
        "folding a path under `certify-all` would make an empty chain read
         :proof — the strongest tier in the vocabulary")
    (is (not= (:tier (certificate/certify-all []))
              (path-witness/compose-tier []))))
  (testing "and the bottom meets nothing, not even the weakest tier"
    (is (false? (path-witness/meets-tier? (path-witness/compose-tier []) :none)))
    (is (false? (path-witness/meets-tier? (path-witness/compose-tier [])
                                          :structural)))))

(deftest composition-is-the-floor-of-the-chain
  (is (= :structural
         (path-witness/compose-tier [(proven :proof)
                                     (proven :structural)
                                     (proven :typed)]))
      "the weakest edge decides, not the first and not the strongest")
  (is (= :structural (path-witness/compose-tier [(proven :structural)]))
      "a single edge composes to its own tier")
  (is (= :none (path-witness/compose-tier [(proven :proof) (proven :none)]))
      ":none is a REAL tier discharged by a proven certificate, so it composes
       as the floor rather than collapsing to the unknown bottom")
  (testing "order cannot change a floor"
    (is (= (path-witness/compose-tier [(proven :malli) (proven :proof)])
           (path-witness/compose-tier [(proven :proof) (proven :malli)])))))

(deftest an-undischarged-edge-drags-the-whole-chain-to-unknown
  (doseq [[label blind]
          [["no certificate at all" {}]
           ["a nil certificate" {:edge/certificate nil}]
           ["a certificate that is not even a map" {:edge/certificate :nope}]
           ["a tier outside the vocabulary" (edge :handwave :proven)]
           ["a tier that was never proven" (edge :proof :unknown)]
           ["a refuted certificate" (edge :proof :refuted)]
           ["a certificate still awaiting review" (edge :proof :needs-review)]]]
    (testing label
      (is (= :unknown (path-witness/edge-tier blind)))
      (is (= :unknown
             (path-witness/compose-tier [(proven :proof) blind (proven :proof)]))
          "one blind edge is enough — strong neighbours never average it away")
      (is (false? (path-witness/meets-tier?
                   (path-witness/compose-tier [(proven :proof) blind])
                   :structural))))))

(deftest every-edge-is-reported-in-order-including-the-blind-ones
  (let [edges [(proven :typed) {} (proven :none)]]
    (is (= [:typed :unknown :none] (path-witness/edge-tiers edges)))
    (is (= (count edges) (count (path-witness/edge-tiers edges)))
        "an edge that discharges nothing is reported, never dropped")))

(deftest meeting-a-tier-refuses-whatever-it-cannot-read
  (is (true? (path-witness/meets-tier? :typed :structural)))
  (is (true? (path-witness/meets-tier? :typed :typed)))
  (is (true? (path-witness/meets-tier? :none :none)))
  (is (false? (path-witness/meets-tier? :structural :typed)))
  (testing "an unreadable side never passes"
    (is (false? (path-witness/meets-tier? :unknown :none)))
    (is (false? (path-witness/meets-tier? :proof :unknown)))
    (is (false? (path-witness/meets-tier? :proof :handwave))
        "an unregistered demand is refused, never treated as satisfied")
    (is (false? (path-witness/meets-tier? :proof nil)))
    (is (false? (path-witness/meets-tier? nil :none)))))

(deftest a-shortfall-is-typed-evidence-and-only-a-pass-is-nil
  (testing "a chain at or above the bar passes with nil"
    (is (nil? (path-witness/composition-shortfall
               [(proven :typed) (proven :malli)] :structural)))
    (is (nil? (path-witness/composition-shortfall
               [(proven :structural)] :structural))))
  (testing "a chain below the bar names its own floor"
    (let [shortfall (path-witness/composition-shortfall
                     [(proven :typed) (proven :structural)] :malli)]
      (is (= :structural (:path/composed-tier shortfall)))
      (is (= [:typed :structural] (:path/edge-tiers shortfall)))
      (is (= :malli (:path/required-tier shortfall)))))
  (testing "an empty chain is a shortfall, never a pass"
    (is (= :unknown
           (:path/composed-tier
            (path-witness/composition-shortfall [] :none))))
    (is (= [] (:path/edge-tiers (path-witness/composition-shortfall [] :none)))))
  (testing "a demand nobody can read is a shortfall too"
    (is (some? (path-witness/composition-shortfall
                [(proven :proof)] :handwave)))))
