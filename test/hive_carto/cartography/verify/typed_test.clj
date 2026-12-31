(ns hive-carto.cartography.verify.typed-test
  "The :typed rung — static type PRESERVATION.

   The load-bearing claim: a refactor that MOVES a fn's m/=> contract has
   changed its declared behaviour, and we can say so without a type-checker.
   The checker's absence must SKIP (capping the tier), never pass."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-carto.cartography.verify.typed :as typed]
            [hive-carto.cartography.verify.producer :as prod]))

(def before
  {"n/f" [:=> [:cat :int] :int]
   "n/g" [:=> [:cat :string] :string]})

(deftest a-moved-contract-fails-without-a-checker
  (testing "changing a fn's m/=> return type is a FAIL — no checker needed"
    (let [moved (assoc before "n/f" [:=> [:cat :int] :string])
          diff  (typed/signature-diff before moved)]
      (is (= #{"n/f"} (:changed diff)))
      (is (not (typed/signatures-preserved? diff)))))

  (testing "REMOVING a contract is a fail — the spine cannot silently thin out"
    (let [diff (typed/signature-diff before (dissoc before "n/f"))]
      (is (= #{"n/f"} (:removed diff)))
      (is (not (typed/signatures-preserved? diff)))))

  (testing "ADDING a contract is allowed — annotating an unannotated fn
            strengthens the spine, it does not move an existing contract"
    (let [diff (typed/signature-diff before (assoc before "n/h" [:=> [:cat :int] :int]))]
      (is (= #{"n/h"} (:added diff)))
      (is (empty? (:changed diff)))
      (is (typed/signatures-preserved? diff))))

  (testing "an untouched contract set is preserved"
    (is (typed/signatures-preserved? (typed/signature-diff before before)))))

(deftest the-rung-verdicts
  (testing "a moved contract FAILS the rung outright, whatever the checker says"
    (with-redefs [typed/capture-signatures (fn [_] (assoc before "n/f" [:=> [:cat :int] :string]))]
      (let [rep (typed/verify {:ns 'some.ns :before-signatures before})]
        (is (= :fail (:status rep)))
        (is (= 3 (:rung rep)))
        (is (= :typed (:key rep)))
        (is (= #{"n/f"} (get-in rep [:details :changed]))))))

  (testing "intact contracts + NO checker => :skip, never :ok. An absent rung
            caps the certificate tier; it must not pass by default"
    (with-redefs [typed/capture-signatures (fn [_] before)
                  typed/check-ns           (fn [_] :skip)]
      (let [rep (typed/verify {:ns 'some.ns :before-signatures before})]
        (is (= :skip (:status rep)))
        (is (= :dependency-missing (get-in rep [:details :reason]))))))

  (testing "intact contracts + a checker that passes => :ok"
    (with-redefs [typed/capture-signatures (fn [_] before)
                  typed/check-ns           (fn [_] :ok)]
      (is (= :ok (:status (typed/verify {:ns 'some.ns :before-signatures before}))))))

  (testing "intact contracts + a checker that rejects => :fail"
    (with-redefs [typed/capture-signatures (fn [_] before)
                  typed/check-ns           (fn [_] :fail)]
      (is (= :fail (:status (typed/verify {:ns 'some.ns :before-signatures before})))))))

(deftest capture-reads-real-m=>-annotations
  (testing "the spine is real: it captures the m/=> contracts of a live ns"
    (let [sigs (typed/capture-signatures 'hive-carto.cartography.verify.producer)]
      (is (pos? (count sigs)))
      (is (contains? sigs "hive-carto.cartography.verify.producer/certify")))))
