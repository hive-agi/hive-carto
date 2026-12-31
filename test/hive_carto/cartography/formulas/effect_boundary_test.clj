;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.formulas.effect-boundary-test
  "The SECOND shipped rewrite strategy — `:hive.formula.rewrite/delegate-to-boundary`
   driving the `:effect-boundary` formula.

   It is the seam's proof of openness in the shape that matters: a brownfield
   rewrite the planner has never heard of, reached by REGISTERING a strategy
   and naming it on an EDN entry. `formulas.plan` carries no boundary shape —
   it hands the strategy `:ns-by-role` and folds what comes back.

   Contracts pinned here:
   - the target's body is HOISTED into the generated boundary ns
   - the target is rewritten to delegate through an aliased require, with every
     argument passed through and visibility preserved
   - the new edge target-ns -> boundary-ns is declared
   - shapes the harvester cannot re-emit faithfully (multi-arity, destructured
     args) are REFUSED, never guessed"
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-dsl.result :as r]
            [hive-carto.cartography.formulas.all]
            [hive-carto.cartography.formulas.plan :as plan]
            [hive-carto.cartography.formulas.registry :as registry]
            [hive-carto.cartography.formulas.rewrites :as rewrites]
            [hive-spi.schema.registry :as reg]
            [malli.core :as m]))

;; =============================================================================
;; Fixtures
;; =============================================================================

(defn- shipped
  [fname]
  (:ok (registry/parse-entry
        (slurp (io/resource (str "carto/formulas/" fname))))))

(def legacy-source
  (str "(defn charge!\n"
       "  \"Charges the order.\"\n"
       "  [order amount]\n"
       "  (jdbc/execute! (:db order)\n"
       "                 [\"insert into charges values (?, ?)\" (:id order) amount])\n"
       "  (audit/log! order))"))

(def private-source
  (str "(defn- charge!\n"
       "  [order amount]\n"
       "  (audit/log! order amount))"))

(defn- facts-with
  [source]
  {:nses  #{"acme.billing.legacy"}
   :forms {"acme.billing.legacy/charge!"
           {:file     "src/acme/billing/legacy.clj"
            :source   source
            :args     '[order amount]
            :requires [{:ns "next.jdbc" :as "jdbc"}
                       {:ns "acme.audit" :as "audit"}]}}})

(def facts (facts-with legacy-source))

(def bindings
  {:base-ns   "acme.billing"
   :base-path "acme/billing"
   :fn-name   'charge!
   :rewrites  [{:qn "acme.billing.legacy/charge!"}]})

(defn- plan-boundary
  ([] (plan-boundary bindings facts))
  ([bindings facts]
   (plan/plan (shipped "effect_boundary.edn")
              {:bindings bindings :mode :brownfield :facts facts})))

(defn- op-of
  [delta kind]
  (first (filter #(= kind (:op %)) (:ops delta))))

;; =============================================================================
;; b1 — the whole vertical
;; =============================================================================

(deftest the-body-is-hoisted-and-the-target-delegates
  (let [res   (plan-boundary)
        delta (:ok res)]
    (is (r/ok? res) (pr-str (:error res)))
    (is (m/validate (reg/schema :hive.formula/delta) delta))

    (testing "the boundary ns is created carrying the hoisted body"
      (let [create (op-of delta :create-ns)]
        (is (= "acme.billing.boundary" (:ns create)))
        (is (= "src/acme/billing/boundary.clj" (:file create)))
        (is (str/includes? (:source create) "(defn charge!"))
        (is (str/includes? (:source create) "jdbc/execute!"))
        (is (str/includes? (:source create) "audit/log!"))
        (testing "requires follow the body that uses them"
          (is (some #(= "next.jdbc" (:ns %)) (:requires create)))
          (is (some #(= "acme.audit" (:ns %)) (:requires create))))))

    (testing "the target requires the boundary under the `boundary` alias"
      (is (= {:op :add-require :file "src/acme/billing/legacy.clj"
              :ns "acme.billing.boundary" :as "boundary"}
             (op-of delta :add-require))))

    (testing "and its body becomes a delegation passing every arg through"
      (let [rw (op-of delta :rewrite-form)]
        (is (= "acme.billing.legacy/charge!" (:qn rw)))
        (is (str/includes? (:source rw) "(boundary/charge! order amount)"))
        (is (str/includes? (:source rw) "Delegates to the boundary."))
        (testing "the hoisted effects are gone from the target"
          (is (not (str/includes? (:source rw) "jdbc/execute!"))))))

    (testing "the new edge is declared"
      (is (some #(= {:from "acme.billing.legacy" :to "acme.billing.boundary"} %)
                (:allowed-new-edges delta))))))

(deftest visibility-is-preserved
  (let [delta (:ok (plan-boundary bindings (facts-with private-source)))
        rw    (op-of delta :rewrite-form)]
    (is (str/starts-with? (:source rw) "(defn- charge!"))))

(deftest an-existing-boundary-ns-is-inserted-into-not-collided
  (let [delta (:ok (plan-boundary bindings
                                  (update facts :nses conj "acme.billing.boundary")))]
    (is (nil? (op-of delta :create-ns)))
    (let [ins (op-of delta :insert-form)]
      (is (= "acme.billing.boundary" (:ns ins)))
      (is (str/includes? (:source ins) "(defn charge!")))))

;; =============================================================================
;; b2 — the harvester refuses what it cannot re-emit
;; =============================================================================

(deftest multi-arity-is-refused
  (let [src (str "(defn charge!\n"
                 "  ([order] (charge! order 0))\n"
                 "  ([order amount] (audit/log! order amount)))")
        res (plan-boundary bindings (facts-with src))]
    (is (r/err? res))
    (is (= :formula/multi-arity-unsupported (:error res)))))

(deftest destructured-args-are-refused
  (let [src "(defn charge!\n  [{:keys [id]} amount]\n  (audit/log! id amount))"
        res (plan-boundary bindings (facts-with src))]
    (is (r/err? res))
    (is (= :formula/destructured-args (:error res)))))

(deftest a-body-less-defn-is-refused
  (let [res (plan-boundary bindings (facts-with "(defn charge! [order amount])"))]
    (is (r/err? res))
    (is (= :formula/unparsable-target (:error res)))))

(deftest an-unknown-target-is-the-planners-refusal
  (let [res (plan-boundary (assoc bindings :rewrites
                                  [{:qn "acme.billing.legacy/nope"}])
                           facts)]
    (is (r/err? res))
    (is (= :formula/unknown-qn (:error res)))))

;; =============================================================================
;; b3 — registry surface
;; =============================================================================

(deftest the-strategy-is-registered-and-named-by-the-entry
  (is (rewrites/known? :hive.formula.rewrite/delegate-to-boundary))
  (is (= :hive.formula.rewrite/delegate-to-boundary
         (:rewrite-fn (shipped "effect_boundary.edn"))))
  (testing "the entry is brownfield-only — there is nothing to hoist greenfield"
    (is (= #{:brownfield} (:modes (shipped "effect_boundary.edn"))))))

(deftest harvest-body-is-directly-addressable
  (let [res (rewrites/harvest-body legacy-source)]
    (is (r/ok? res))
    (is (= ["order" "amount"] (:args (:ok res))))
    (is (false? (:private? (:ok res))))
    (testing "the docstring is dropped, not hoisted into the boundary"
      (is (not (str/includes? (:body (:ok res)) "Charges the order."))))))
