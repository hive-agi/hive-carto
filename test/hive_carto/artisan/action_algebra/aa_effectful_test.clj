;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.artisan.action-algebra.aa-effectful-test
  "Effectful oracle round-trips for the merge gate (A2) + commit! (B0/B0c),
   driven through `aa-test-kit` instead of manual nREPL probes. These exercise
   the REAL apply -> reload -> verify -> rollback -> reload path on an ephemeral
   on-classpath fixture, which the synthetic verdict tests cannot reach. Each
   test asserts the verdict AND that disk + the live var image are restored."
  (:require [clojure.test :refer [deftest testing is use-fixtures]]
            [hive-carto.artisan.action-algebra.aa-test-kit :as kit]))

;; sweep crash-litter before and after the suite, then restore whatever the
;; scratch dir held before (a tracked file there must survive the run)
(use-fixtures :once kit/preserving-scratch)

(deftest preserving-scratch-restores-what-the-dir-held
  (testing "a file present before the run is back, byte for byte, after a sweep"
    (let [f (clojure.java.io/file (kit/fixtures-dir) "aa_kit_sentinel.clj")]
      (try
        (clojure.java.io/make-parents f)
        (spit f ";; sentinel\n")
        (kit/preserving-scratch (fn [] (is (not (.exists f)) "swept during the run")))
        (is (= ";; sentinel\n" (slurp f)) "restored after the run")
        (finally (.delete f))))))

(deftest verify-merge-detects-behaviour-divergence
  (testing "an inc-rewrite changes outputs => :divergent, every sample a fault, no trace left"
    (kit/with-fixture [h "vm-div" "(defn f [x] x)"]
      (let [r (kit/verify-merge-roundtrip h "f" "(defn f [x] (inc x))" [[5] [10]] [5])]
        (is (= :divergent (:verdict r)))
        (is (= :divergent (:behavior r)))
        (is (= 2 (:n-faults r)) "both sampled inputs diverged")
        (is (:disk-restored? r))
        (is (:image-restored? r))))))

(deftest verify-merge-accepts-behaviour-preserving-rewrite
  (testing "identity-rewrite preserves outputs => :verified (proves the gate is not trivially divergent)"
    (kit/with-fixture [h "vm-eq" "(defn f [x] x)"]
      (let [r (kit/verify-merge-roundtrip h "f" "(defn f [x] (identity x))" [[5] [-3] [0]] [5])]
        (is (= :verified (:verdict r)))
        (is (= 3 (:samples-run r)))
        (is (:disk-restored? r))
        (is (:image-restored? r))))))

(deftest verify-merge-reload-is-what-makes-it-honest
  (testing "without the post-apply reload the oracle would read pre==post (false :verified);
            a real divergence proves the reload fired"
    (kit/with-fixture [h "vm-honest" "(defn g [x] (* x 2))"]
      (let [r (kit/verify-merge-roundtrip h "g" "(defn g [x] (* x 3))" [[2] [7]] [2])]
        (is (= :divergent (:verdict r)) "2*2=4 vs 2*3=6 must be caught")
        (is (:image-restored? r))))))

(deftest verify-merge-auto-gen-samples-from-fdef
  (testing "B0c/B2: with NO explicit samples, auto-gen fills from a clojure.spec fdef
            and still catches divergence (proves :auto-gen? is forwarded + the skip-guard
            runs the leg on empty samples when auto-gen is on)"
    (kit/with-fixture [h "vm-autogen"
                       "(require '[clojure.spec.alpha :as s])\n(defn f [x] x)\n(s/fdef f :args (s/cat :x int?))"]
      (let [r (kit/verify-merge-roundtrip h "f" "(defn f [x] (inc x))" [] [5])]
        (is (= :divergent (:verdict r)) "auto-gen sampled int? args; inc diverges from identity")
        (is (pos? (:n-faults r)))
        (is (:disk-restored? r))
        (is (:image-restored? r))))))

(deftest commit-blocks-and-rolls-back-on-divergence
  (testing "B0c: commit! with explicit samples on a diverging rewrite => :behavior-violation,
            rolled back, nothing appended (clean — no store mutation)"
    (kit/with-fixture [h "c-div" "(defn f [x] x)"]
      (let [r (kit/commit-divergent-roundtrip h "f" "(defn f [x] (inc x))" [[5] [10]] [5])]
        (is (= :behavior-violation (:error r)))
        (is (= :divergent (:verdict r)))
        (is (true? (:rolled-back? r)))
        (is (:disk-restored? r))
        (is (:image-restored? r))))))
