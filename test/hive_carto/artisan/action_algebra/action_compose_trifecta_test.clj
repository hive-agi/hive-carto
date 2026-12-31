;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.action-compose-trifecta-test
  "Composition of Actions: `compose` is the free monoid over Action with
   `noop` as identity, and a composite owes and touches the union of what
   its members owe and touch."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check :as tc]
            [clojure.test.check.properties :as prop]
            [malli.generator :as mg]
            [hive-schemas.test :as hst]
            [hive-carto.artisan.action-algebra.action :as action]
            [hive-carto.test-support.contract-io :as cio]))

(defn- atoms-of
  "The atomic Actions a composite stands for (test-local reading)."
  [a]
  (case (:adt/variant a)
    :action/seq  (mapcat atoms-of (action/members a))
    :action/noop []
    [a]))

;; THEOREM: compose returns the normal form of its inputs' atoms: noop for
;; none, the atom for one, one flat seq otherwise.
(hst/deftrifecta-from-schema compose-is-the-normal-form
  action/compose
  {:in  (cio/in #'action/compose)
   :out (cio/out #'action/compose)
   :rel (fn [args out]
          (let [as (vec (mapcat atoms-of args))]
            (case (count as)
              0 (= out action/noop)
              1 (= out (first as))
              (and (= :action/seq (:adt/variant out))
                   (= as (:actions out))
                   (not-any? #(#{:action/seq :action/noop} (:adt/variant %))
                             (:actions out))))))
   :num-tests 100})

(def ^:private gen-action (mg/generator action/ActionSchema))

(deftest compose-is-associative
  (is (:pass? (tc/quick-check 100
               (prop/for-all [a gen-action b gen-action c gen-action]
                 (= (action/compose (action/compose a b) c)
                    (action/compose a (action/compose b c))))))))

(deftest noop-is-the-identity
  (is (:pass? (tc/quick-check 100
               (prop/for-all [a gen-action]
                 (let [n (action/compose a)]
                   (= n (action/compose action/noop a) (action/compose a action/noop))))))))

(deftest composite-owes-the-union-of-member-laws
  (is (:pass? (tc/quick-check 100
               (prop/for-all [a gen-action b gen-action]
                 (let [ab (action/compose a b)]
                   (and (every? (set (action/laws-for ab))
                                (concat (action/laws-for a) (action/laws-for b)))
                        (= (action/touched-files ab)
                           (into (action/touched-files a) (action/touched-files b)))
                        (every? (action/touched-addresses ab)
                                (concat (action/touched-addresses a)
                                        (action/touched-addresses b))))))))))

(deftest composite-examples
  (let [mv {:adt/type :Action :adt/variant :action/move-form :qn "a/x" :to-file "b.clj"}
        rn {:adt/type :Action :adt/variant :action/rename-symbol :qn "a/y" :new-name "z"}
        s  (action/compose mv action/noop (action/compose rn))]
    (testing "a seq of two names both members, flat"
      (is (= [mv rn] (:actions s)))
      (is (= #{"b.clj"} (action/touched-files s)))
      (is (= [:law/effect-flows-inward :law/deps-flow-inward :law/behavior-preserved]
             (action/laws-for s))))
    (testing "noop owes and touches nothing"
      (is (= [] (action/laws-for action/noop)))
      (is (= #{} (action/touched-addresses action/noop))))
    (testing "a malformed seq member is skipped"
      (is (= [rn] (action/members {:adt/type :Action :adt/variant :action/seq
                                   :actions [rn {:x 1} 7]}))))))
