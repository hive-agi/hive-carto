;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.formulas.remove-dead-form-test
  "dead-code -> `:remove-dead-form`, the only projection whose product
   destroys code.

   The detector reports four confidence bands. Exactly ONE of them is
   expressible as a deletion, and this suite exists mostly to pin what the
   other three do: nothing. A public def may have consumers outside the
   scanned scope; a multimethod upstream means dynamic dispatch is hiding
   edges; a def with callers is by definition reached. Proposing a deletion
   on any of those is proposing it on an unknown.

   Contracts pinned here:
   - only a PRIVATE, zero-caller, no-dynamic-dispatch def matches a rule
   - the rule carries the lowest confidence of any built-in, so a deletion is
     proposed and never auto-applied
   - the strategy re-reads the target's head and visibility before emitting:
     a stale index must not drive a delete
   - the op is `:delete-form`, which is not expressible in greenfield at all"
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-dsl.result :as r]
            [hive-carto.cartography.detectors.dead-code :as dc]
            [hive-carto.cartography.formulas.all]
            [hive-carto.cartography.formulas.binds :as binds]
            [hive-carto.cartography.formulas.emit :as emit]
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

(def ^:private target-qn "acme.svc/helper")
(def ^:private target-file "src/acme/svc.clj")

(def private-source "(defn- helper [x] (inc x))")

(defn- row
  ([] (row {}))
  ([overrides]
   (merge {:qn                    target-qn
           :file                  target-file
           :line                  30
           :form-type             "defn-"
           :visibility            "private"
           :caller-count          0
           :callers               []
           :multimethod-upstream? false
           :reason                "private with zero callers"
           :confidence            0.7}
          overrides)))

(defn- smell
  ([] (smell {}))
  ([overrides] (merge (dc/row->smell (row)) overrides)))

(defn- hydrated
  ([] (hydrated (smell) private-source))
  ([s source] (hydrate/hydrate s (constantly {:source source :args '[x]}))))

(use-fixtures :each
  (fn [t] (try (t) (finally (hydrate/unregister-fetcher!)))))

;; =============================================================================
;; d1 — the projection
;; =============================================================================

(deftest row-projects-to-the-closed-variant-and-the-base-smell
  (let [s (dc/row->smell (row))]
    (is (m/validate (reg/schema :hive.formula/smell.dead-code) s))
    (is (m/validate (reg/schema :hive.formula/smell) s))
    (is (= :dead-code (:kind s)))
    (is (= ["defn-" "private" 0 false]
           [(:form-type s) (:visibility s) (:caller-count s)
            (:multimethod-upstream? s)]))
    (testing "detector-only fields are dropped"
      (is (nil? (:reason s)))
      (is (nil? (:confidence s)))
      (is (nil? (:callers s))))))

(deftest a-row-missing-a-gate-fact-is-not-a-candidate
  (doseq [[label o] [["no visibility" {:visibility nil}]
                     ["odd visibility" {:visibility "internal"}]
                     ["no caller count" {:caller-count nil}]
                     ["no dispatch flag" {:multimethod-upstream? nil}]
                     ["no form-type" {:form-type "  "}]
                     ["no qn" {:qn nil}]
                     ["no file" {:file nil}]]]
    (is (nil? (dc/row->smell (row o))) label)))

;; =============================================================================
;; d2 — the gate: three of the four bands propose nothing
;; =============================================================================

(deftest only-a-private-unreached-def-matches-a-rule
  (is (= :needs-review (:status (rules/select (hydrated))))))

(deftest a-public-def-matches-no-rule
  (is (= :no-match
         (:status (rules/select (hydrated (smell {:visibility "public"
                                                  :form-type "defn"})
                                          "(defn helper [x] x)"))))
      "the scope's call graph cannot see consumers outside it"))

(deftest a-def-with-callers-matches-no-rule
  (is (= :no-match (:status (rules/select (hydrated (smell {:caller-count 2})
                                                    private-source))))))

(deftest a-multimethod-upstream-matches-no-rule
  (is (= :no-match
         (:status (rules/select (hydrated (smell {:multimethod-upstream? true})
                                          private-source))))
      "dynamic dispatch hides edges — the candidate may secretly be live"))

;; =============================================================================
;; d3 — selection
;; =============================================================================

(deftest a-coordinate-only-row-cannot-bind
  (let [sel (rules/select (smell))]
    (is (= :remove-dead-form (:formula sel)))
    (is (= :needs-review (:status sel)))
    (is (= :formula/insufficient-smell (:reason sel)))))

(deftest deletion-carries-the-lowest-confidence-of-any-builtin
  (let [sel  (rules/select (hydrated))
        confs (map :confidence (rules/rules))]
    (is (= :dead-code->remove-dead-form (:rule/id sel)))
    (is (= 0.5 (:confidence sel)))
    (is (= 0.5 (apply min confs))
        "no built-in rule proposes anything with less confidence than a delete")
    (is (= {:base-ns  "acme.svc"
            :rewrites [{:qn target-qn :form-type "defn-"}]}
           (:bindings sel)))))

;; =============================================================================
;; d4 — the delta
;; =============================================================================

(defn- shipped-entry
  []
  (:ok (registry/parse-entry
        (slurp (io/resource "carto/formulas/remove_dead_form.edn")))))

(defn- plan-of
  [sel]
  (plan/plan (shipped-entry) (select-keys sel [:bindings :mode :facts])))

(deftest the-delta-is-exactly-one-delete
  (let [res   (plan-of (rules/select (hydrated)))
        delta (:ok res)]
    (is (r/ok? res) (pr-str (:error res)))
    (is (m/validate (reg/schema :hive.formula/delta) delta))
    (is (= [{:op :delete-form :qn target-qn :file target-file}] (:ops delta)))
    (is (= [] (:allowed-new-edges delta)))
    (testing "and it is not additive, so no greenfield path can carry it"
      (is (not (emit/greenfield-additive?
                (:ok (emit/delta->patch delta))))))))

(deftest a-target-that-no-longer-matches-the-index-is-refused
  (testing "the head symbol moved"
    (is (= :formula/stale-form-type
           (:error (plan-of (rules/select (hydrated (smell) "(def helper 1)")))))))
  (testing "the target is no longer private"
    (is (= :formula/target-not-private
           (:error (plan-of (rules/select
                             (hydrated (smell {:form-type "defn"})
                                       "(defn helper [x] x)")))))))
  (testing "the target does not parse"
    (is (= :formula/unparsable-target
           (:error (plan-of (rules/select (hydrated (smell) "(not a form"))))))))

;; =============================================================================
;; d5 — registry surface
;; =============================================================================

(deftest the-projection-is-registered-not-hardcoded
  (is (= :hive.formula/smell.dead-code (get (rules/variants) :dead-code)))
  (is (contains? (rules/binds) :remove-dead-form/dead->remove-bindings))
  (is (some #(= :dead-code->remove-dead-form (:rule/id %)) (rules/rules)))
  (is (rewrites/known? :hive.formula.rewrite/remove-dead-form))
  (testing "the entry names the strategy and generates no namespace"
    (let [entry (shipped-entry)]
      (is (= :hive.formula.rewrite/remove-dead-form (:rewrite-fn entry)))
      (is (= [] (get-in entry [:blueprint :nses])))
      (is (= #{:brownfield} (:modes entry))
          "a construction formula cannot express a delete")))
  (testing "the bind-fn is directly addressable and fails closed"
    (is (r/err? (binds/dead->remove-bindings (smell))))
    (is (r/ok? (binds/dead->remove-bindings
                (assoc (smell) :source private-source))))))
