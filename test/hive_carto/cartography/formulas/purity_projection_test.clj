;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.formulas.purity-projection-test
  "The FIRST Class-B smell projection:
   purity-taint rows -> the `:effect-boundary` formula.

   Class-B means the formula is rewrite-shaped, so it needs the target's
   :source/:args — which this detector, like every detector but case-ladder,
   does not emit. `formulas.hydrate` supplies them at selection time.

   Contracts pinned here:
   - the detector row carries `:direct?`, and `row->smell` refuses an
     untainted row
   - the projected smell satisfies both the closed variant and the base smell
   - a TRANSITIVELY-tainted defn is NOT a boundary candidate: it owns no
     effect forms, so the whole body would move under a name that lies
   - a coordinate-only smell cannot bind; the same row hydrated binds and
     plans the whole effect-boundary vertical
   - the selection lands :needs-review — hoisting effects is never auto-applied"
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-dsl.result :as r]
            [hive-carto.cartography.detectors.purity-taint :as pt]
            [hive-carto.cartography.formulas.all]
            [hive-carto.cartography.formulas.binds :as binds]
            [hive-carto.cartography.formulas.hydrate :as hydrate]
            [hive-carto.cartography.formulas.plan :as plan]
            [hive-carto.cartography.formulas.registry :as registry]
            [hive-carto.cartography.formulas.rules :as rules]
            [hive-spi.schema.registry :as reg]
            [malli.core :as m]))

;; =============================================================================
;; Fixtures
;; =============================================================================

(def charge-source
  (str "(defn charge!\n"
       "  \"Charges the order.\"\n"
       "  [order amount]\n"
       "  (jdbc/execute! (:db order)\n"
       "                 [\"insert into charges values (?, ?)\" (:id order) amount])\n"
       "  (audit/log! order))"))

(def ^:private target-qn "acme.billing.legacy/charge!")
(def ^:private target-file "src/acme/billing/legacy.clj")

(def ^:private fetched
  {:file     target-file
   :source   charge-source
   :args     '[order amount]
   :requires [{:ns "next.jdbc" :as "jdbc"}
              {:ns "acme.audit" :as "audit"}]})

(defn- stub-fetcher
  [qn]
  (fn [asked] (when (= qn asked) fetched)))

(defn- row
  ([] (row {}))
  ([overrides]
   (merge {:qn         target-qn
           :file       target-file
           :line       12
           :reason     "direct io effect"
           :confidence 1.0
           :effect-set #{:io :state}
           :direct?    true}
          overrides)))

(defn- smell
  ([] (smell {}))
  ([overrides] (merge (pt/row->smell (row)) overrides)))

(use-fixtures :each
  (fn [t] (try (t) (finally (hydrate/unregister-fetcher!)))))

;; =============================================================================
;; p1 — the detector row now carries the fact the rule needs
;; =============================================================================

(deftest the-row-reports-whether-the-taint-is-direct
  (let [effect-map {"ns/A" {:effects #{:io}    :direct? true}
                    "ns/B" {:effects #{:clock} :direct? false}}
        rows       [{:qn "ns/A" :file "src/a.clj" :line 1}
                    {:qn "ns/B" :file "src/b.clj" :line 2}]
        out        (pt/rows->candidates rows effect-map)
        by-qn      (into {} (map (juxt :qn identity)) out)]
    (is (true?  (:direct? (get by-qn "ns/A"))))
    (is (false? (:direct? (get by-qn "ns/B"))))
    (testing "the pre-existing row shape is untouched"
      (is (= 1.0  (:confidence (get by-qn "ns/A"))))
      (is (= 0.95 (:confidence (get by-qn "ns/B"))))
      (is (= #{:io} (:effect-set (get by-qn "ns/A")))))))

;; =============================================================================
;; p2 — the projection
;; =============================================================================

(deftest row-projects-to-the-closed-variant-and-the-base-smell
  (let [s (pt/row->smell (row))]
    (is (m/validate (reg/schema :hive.formula/smell.purity-taint) s))
    (is (m/validate (reg/schema :hive.formula/smell) s)
        "every variant also satisfies the base smell contract")
    (is (= :purity-taint (:kind s)))
    (is (= #{:io :state} (:effect-set s)))
    (is (true? (:direct? s)))
    (testing "detector-only fields are dropped"
      (is (nil? (:reason s)))
      (is (nil? (:confidence s))))))

(deftest an-untainted-or-uncoordinated-row-is-not-a-candidate
  (is (nil? (pt/row->smell (row {:effect-set #{}}))))
  (is (nil? (pt/row->smell (row {:effect-set nil}))))
  (is (nil? (pt/row->smell (row {:file nil}))))
  (is (nil? (pt/row->smell (row {:qn nil}))))
  (testing "a row with no :line still projects — :line is optional"
    (is (some? (pt/row->smell (dissoc (row) :line))))))

;; =============================================================================
;; p3 — the gate: transitive taint is not a boundary
;; =============================================================================

(deftest transitive-taint-matches-no-rule
  (let [sel (rules/select (smell {:direct? false}))]
    (is (= :no-match (:status sel))
        "a defn tainted only through a callee owns no effect forms to hoist")))

(deftest a-malformed-purity-taint-smell-is-refused-before-any-rule
  (let [sel (rules/select (assoc (smell) :effect-set #{"io"}))]
    (is (= :needs-review (:status sel)))
    (is (= :formula/invalid-smell (:reason sel)))
    (is (= :purity-taint (:kind sel)))))

;; =============================================================================
;; p4 — hydration is what unblocks the bind
;; =============================================================================

(deftest a-coordinate-only-taint-cannot-bind
  (let [sel (rules/select (smell))]
    (is (= :needs-review (:status sel)))
    (is (= :formula/insufficient-smell (:reason sel)))
    (is (= :effect-boundary (:formula sel))
        "the rule matched — only the bind-fn refused")))

(deftest the-same-row-hydrated-binds-the-effect-boundary-formula
  (hydrate/register-fetcher! (stub-fetcher target-qn))
  (let [sel (rules/select (hydrate/hydrate (smell)))]
    (is (= :effect-boundary (:formula sel)))
    (is (= :purity-taint->effect-boundary (:rule/id sel)))
    (is (= :brownfield (:mode sel)))
    (testing "hoisting effects never auto-applies"
      (is (= :needs-review (:status sel)))
      (is (= 0.7 (:confidence sel)))
      (is (nil? (:reason sel)) "needs-review by CONFIDENCE, not by refusal"))
    (testing "the boundary is a child of the target's own namespace"
      (is (= "acme.billing.legacy" (get-in sel [:bindings :base-ns])))
      (is (= "acme/billing/legacy" (get-in sel [:bindings :base-path])))
      (is (= "src" (get-in sel [:bindings :src-dir])))
      (is (= 'charge! (get-in sel [:bindings :fn-name])))
      (is (= [{:qn target-qn}] (get-in sel [:bindings :rewrites]))))
    (testing "the harvested facts reached the plan inputs"
      (is (= charge-source (get-in sel [:facts :forms target-qn :source])))
      (is (= '[order amount] (get-in sel [:facts :forms target-qn :args]))))))

(deftest only-the-confidence-holds-the-selection-back
  (hydrate/register-fetcher! (stub-fetcher target-qn))
  (let [sel (rules/select (hydrate/hydrate (smell)) {:threshold 0.7})]
    (is (= :auto-select (:status sel)))))

;; =============================================================================
;; p5 — the whole vertical, from detector row to BlueprintDelta
;; =============================================================================

(defn- shipped-entry
  []
  (:ok (registry/parse-entry
        (slurp (io/resource "carto/formulas/effect_boundary.edn")))))

(defn- op-of
  [delta kind]
  (first (filter #(= kind (:op %)) (:ops delta))))

(deftest a-detector-row-plans-the-boundary-extraction
  (hydrate/register-fetcher! (stub-fetcher target-qn))
  (let [sel   (rules/select (hydrate/hydrate (smell)))
        res   (plan/plan (shipped-entry)
                         (select-keys sel [:bindings :mode :facts]))
        delta (:ok res)]
    (is (r/ok? res) (pr-str (:error res)))
    (is (m/validate (reg/schema :hive.formula/delta) delta))

    (testing "the effects are hoisted into a generated boundary ns"
      (let [create (op-of delta :create-ns)]
        (is (= "acme.billing.legacy.boundary" (:ns create)))
        (is (= "src/acme/billing/legacy/boundary.clj" (:file create)))
        (is (str/includes? (:source create) "(defn charge!"))
        (is (str/includes? (:source create) "jdbc/execute!"))
        (testing "carrying the requires the hoisted body uses"
          (is (some #(= "next.jdbc" (:ns %)) (:requires create)))
          (is (some #(= "acme.audit" (:ns %)) (:requires create))))))

    (testing "and the tainted defn is left delegating to it"
      (is (= {:op :add-require :file target-file
              :ns "acme.billing.legacy.boundary" :as "boundary"}
             (op-of delta :add-require)))
      (let [rw (op-of delta :rewrite-form)]
        (is (= target-qn (:qn rw)))
        (is (str/includes? (:source rw) "(boundary/charge! order amount)"))
        (is (not (str/includes? (:source rw) "jdbc/execute!")))))

    (testing "the new edge is declared"
      (is (some #(= {:from "acme.billing.legacy"
                     :to   "acme.billing.legacy.boundary"} %)
                (:allowed-new-edges delta))))))

;; =============================================================================
;; p6 — registry surface
;; =============================================================================

(deftest the-projection-is-registered-not-hardcoded
  (is (= :hive.formula/smell.purity-taint
         (get (rules/variants) :purity-taint)))
  (is (contains? (rules/binds) :effect-boundary/taint->boundary-bindings))
  (is (some #(= :purity-taint->effect-boundary (:rule/id %)) (rules/rules)))
  (testing "the bind-fn is directly addressable and fails closed"
    (is (r/err? (binds/taint->boundary-bindings (smell))))
    (is (r/ok? (binds/taint->boundary-bindings (merge (smell) fetched))))
    (testing "a file outside the ns convention cannot be addressed"
      (is (r/err? (binds/taint->boundary-bindings
                   (merge (smell) fetched {:file "src/elsewhere.clj"})))))))
