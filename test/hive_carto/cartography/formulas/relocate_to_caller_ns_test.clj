;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.formulas.relocate-to-caller-ns-test
  "move-cand -> `:relocate-to-caller-ns`, the last rewrite-shaped detector to
   be projected, and the widest edit in the formula layer: it touches the
   moved form's file AND every caller's.

   A relocation is only expressible when the edit is CLOSED — every non-test
   caller in ONE other namespace, none left behind. Anything else and the move
   breaks call sites the delta does not touch, so those rows match no rule and
   stay a report for a human.

   Contracts pinned here:
   - the delta is one `:move-forms` plus one `:rewrite-form` per caller
   - each caller's `alias/f` becomes a bare `f`, since the fn now lives there
   - the name-collision check is hydration itself: the target qn rides in
     `:related-qns`, and facts coming back for it mean the name is taken
   - a caller that used `:refer` is refused — its call site already reads
     bare, so the edit belongs to the ns form
   - the source namespace's require is NOT removed"
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-dsl.result :as r]
            [hive-carto.cartography.detectors.move-cand :as mc]
            [hive-carto.cartography.formulas.all]
            [hive-carto.cartography.formulas.binds :as binds]
            [hive-carto.cartography.formulas.hydrate :as hydrate]
            [hive-carto.cartography.formulas.plan :as plan]
            [hive-carto.cartography.formulas.registry :as registry]
            [hive-carto.cartography.formulas.rewrites :as rewrites]
            [hive-carto.cartography.formulas.rules :as rules]
            [hive-spi.schema.registry :as reg]
            [malli.core :as m]))

;; =============================================================================
;; Fixtures
;; =============================================================================

(def ^:private moved-qn "shop.orders/normalize")
(def ^:private caller-qn "shop.web/handle")
(def ^:private source-file "src/shop/orders.clj")
(def ^:private target-file "src/shop/web.clj")

(def moved-source "(defn normalize [o] (assoc o :ok true))")
(def caller-source "(defn handle [o]\n  (orders/normalize o))")

(defn- fetcher
  ([] (fetcher {}))
  ([overrides]
   (fn [qn] (or (get overrides qn)
                (case qn
                  "shop.orders/normalize" {:source moved-source :args '[o]
                                           :file source-file}
                  "shop.web/handle" {:source caller-source :args '[o]
                                     :file target-file
                                     :requires [{:ns "shop.orders" :as "orders"}]}
                  nil)))))

(defn- row
  ([] (row {}))
  ([overrides]
   (merge {:qn                   moved-qn
           :file                 source-file
           :line                 5
           :suggested-target-ns  "shop.web"
           :target-caller-qns    [caller-qn]
           :own-ns-caller-count  0
           :other-external-count 0
           :single-target?       true
           :reason               "1 external caller, all in shop.web"
           :confidence           0.85}
          overrides)))

(defn- selection
  ([] (selection {} {}))
  ([row-overrides fetch-overrides]
   (rules/select (hydrate/hydrate (mc/row->smell (row row-overrides))
                                  (fetcher fetch-overrides)))))

(use-fixtures :each
  (fn [t] (try (t) (finally (hydrate/unregister-fetcher!)))))

;; =============================================================================
;; r1 — un-aliasing a call site
;; =============================================================================

(deftest an-aliased-call-becomes-a-bare-one
  (is (= "(defn handle [o]\n  (normalize o))"
         (:ok (rewrites/unalias-source caller-source "orders" "normalize")))))

(deftest every-occurrence-is-un-aliased-and-nothing-else-is
  (let [src "(defn handle [o]\n  (orders/normalize (orders/prepare o)))"
        out (:ok (rewrites/unalias-source src "orders" "normalize"))]
    (is (= "(defn handle [o]\n  (normalize (orders/prepare o)))" out)
        "a sibling fn still reached through the same alias is untouched")))

(deftest a-source-with-no-such-call-is-refused
  (is (= :formula/no-call-site
         (:error (rewrites/unalias-source "(defn handle [o] o)" "orders" "normalize"))))
  (is (= :formula/unparsable-target
         (:error (rewrites/unalias-source "(not a form" "orders" "normalize")))))

(deftest the-alias-and-refer-probes-read-the-requires
  (let [reqs [{:ns "shop.orders" :as "orders"} {:ns "shop.util" :refer ["fmt"]}]]
    (is (= "orders" (rewrites/alias-for-ns reqs "shop.orders")))
    (is (nil? (rewrites/alias-for-ns reqs "shop.util")) "required, but not aliased")
    (is (nil? (rewrites/alias-for-ns reqs "shop.absent")))
    (is (rewrites/refers-name? reqs "fmt" "shop.util"))
    (is (not (rewrites/refers-name? reqs "normalize" "shop.orders")))))

;; =============================================================================
;; r2 — the projection
;; =============================================================================

(deftest row-projects-to-the-closed-variant-and-the-base-smell
  (let [s (mc/row->smell (row))]
    (is (m/validate (reg/schema :hive.formula/smell.move-cand) s))
    (is (m/validate (reg/schema :hive.formula/smell) s))
    (is (= :move-cand (:kind s)))
    (is (= "shop.web/normalize" (:target-qn s))
        "the name the form would take in the target ns")
    (testing "related-qns carries the callers AND the collision probe"
      (is (= [caller-qn "shop.web/normalize"] (:related-qns s))))))

(deftest a-row-with-no-target-or-no-callers-is-not-a-candidate
  (doseq [[label o] [["no target ns" {:suggested-target-ns nil}]
                     ["no callers" {:target-caller-qns []}]
                     ["no census" {:own-ns-caller-count nil}]
                     ["unqualified qn" {:qn "normalize"}]
                     ["no file" {:file nil}]]]
    (is (nil? (mc/row->smell (row o))) label)))

;; =============================================================================
;; r3 — the gate: only a CLOSED move matches
;; =============================================================================

(deftest a-caller-left-behind-matches-no-rule
  (is (= :no-match (:status (selection {:own-ns-caller-count 1} {})))
      "the source ns still uses it — moving would break its own file"))

(deftest callers-in-more-than-one-namespace-match-no-rule
  (is (= :no-match (:status (selection {:single-target? false} {}))))
  (is (= :no-match (:status (selection {:other-external-count 2} {})))
      "a caller outside the target is a site the delta does not touch"))

(deftest a-name-already-taken-in-the-target-is-refused
  (is (= :formula/target-name-taken
         (:reason (selection {} {"shop.web/normalize"
                                 {:source "(defn normalize [x] x)" :file target-file}})))
      "hydration answering for the target qn IS the collision check"))

;; =============================================================================
;; r4 — selection
;; =============================================================================

(deftest an-unhydrated-smell-cannot-bind
  (let [sel (rules/select (mc/row->smell (row)))]
    (is (= :relocate-to-caller-ns (:formula sel)))
    (is (= :needs-review (:status sel)))
    (is (= :formula/insufficient-smell (:reason sel)))))

(deftest the-hydrated-row-binds-one-move-and-one-caller-entry
  (let [sel (selection)]
    (is (= :move-cand->relocate-to-caller-ns (:rule/id sel)))
    (is (= :needs-review (:status sel)))
    (is (= 0.5 (:confidence sel)))
    (let [b (:bindings sel)]
      (is (= ["shop.orders" "shop.web" "normalize"]
             [(:source-ns b) (:target-ns b) (:fn-name b)]))
      (is (= [{:role :move :qn moved-qn
               :target-ns "shop.web" :target-file target-file}
              {:role :caller :qn caller-qn
               :source-ns "shop.orders" :fn-name "normalize"}]
             (:rewrites b))))))

;; =============================================================================
;; r5 — the delta
;; =============================================================================

(defn- shipped-entry
  []
  (:ok (registry/parse-entry
        (slurp (io/resource "carto/formulas/relocate_to_caller_ns.edn")))))

(defn- plan-of
  [sel]
  (plan/plan (shipped-entry) (select-keys sel [:bindings :mode :facts])))

(deftest the-delta-moves-the-form-and-rewrites-the-caller
  (let [res       (plan-of (selection))
        delta     (:ok res)
        [mv rw]   (:ops delta)]
    (is (r/ok? res) (pr-str (:error res)))
    (is (m/validate (reg/schema :hive.formula/delta) delta))
    (is (= 2 (count (:ops delta))))
    (is (= {:op          :move-forms
            :slot        :relocate
            :qns         [moved-qn]
            :target-ns   "shop.web"
            :target-file target-file
            :moves       [{:qn moved-qn :file source-file :source moved-source}]}
           mv))
    (is (= {:op     :rewrite-form
            :qn     caller-qn
            :file   target-file
            :source "(defn handle [o]\n  (normalize o))"}
           rw))
    (is (= [] (:allowed-new-edges delta))
        "the callers already depended on the form; the move removes that edge")))

(deftest a-refer-caller-and-a-caller-that-never-required-it-are-refused
  (testing ":refer — the call site already reads bare, so the edit is to the ns form"
    (is (= :formula/refer-not-supported
           (:error (plan-of (selection {} {caller-qn
                                           {:source "(defn handle [o] (normalize o))"
                                            :file target-file
                                            :requires [{:ns "shop.orders" :refer ["normalize"]}]}}))))))
  (testing "no require of the source ns at all"
    (is (= :formula/no-require-of-source-ns
           (:error (plan-of (selection {} {caller-qn
                                           {:source caller-source
                                            :file target-file
                                            :requires [{:ns "shop.other" :as "x"}]}})))))))

;; =============================================================================
;; r6 — registry surface
;; =============================================================================

(deftest the-projection-is-registered-not-hardcoded
  (is (= :hive.formula/smell.move-cand (get (rules/variants) :move-cand)))
  (is (contains? (rules/binds) :relocate-to-caller-ns/move->relocate-bindings))
  (is (some #(= :move-cand->relocate-to-caller-ns (:rule/id %)) (rules/rules)))
  (is (rewrites/known? :hive.formula.rewrite/relocate-to-caller-ns))
  (testing "the entry names the strategy and generates no namespace"
    (let [entry (shipped-entry)]
      (is (= :hive.formula.rewrite/relocate-to-caller-ns (:rewrite-fn entry)))
      (is (= [] (get-in entry [:blueprint :nses])))
      (is (= #{:brownfield} (:modes entry)))))
  (testing "the bind-fn is directly addressable and fails closed"
    (is (r/err? (binds/move->relocate-bindings (mc/row->smell (row)))))
    (is (r/ok? (binds/move->relocate-bindings
                (hydrate/hydrate (mc/row->smell (row)) (fetcher)))))))
