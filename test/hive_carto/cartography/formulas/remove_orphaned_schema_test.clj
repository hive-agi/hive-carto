;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.formulas.remove-orphaned-schema-test
  "orphaned-schema -> `:remove-orphaned-schema`, the projection that needs no
   hydration.

   Every other brownfield formula fetches its target's source by qn. Here the
   qn is a subject that resolves NOWHERE — that is the condition being
   repaired — so there is nothing to fetch. The satellite's own text is the
   target's source, and the row carries it.

   This also settles the umbrella's premise for this detector: an orphaned
   schema is not a coverage-generation candidate. There is no function left
   for it to describe, so the only honest repair is removal.

   Contracts pinned here:
   - the smell binds straight from the row, with no fetcher installed
   - the op is a POSITION-addressed `:delete-form`
   - the strategy re-reads head and subject before emitting: a stale index
     must not drive a deletion
   - deletion carries the same low confidence as remove-dead-form"
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [hive-dsl.result :as r]
            [hive-carto.cartography.detectors.orphaned-schema :as os]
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

(def ^:private target-qn "acme.svc/gone")
(def ^:private target-file "src/acme/svc.clj")

(def schema-text "(m/=> gone [:=> [:cat :int] :any])")

(defn- row
  ([] (row {}))
  ([overrides]
   (merge {:qn          target-qn
           :file        target-file
           :line        88
           :subject     "gone"
           :schema-head "=>"
           :schema-col  1
           :schema-text schema-text
           :reason      "orphaned schema: …"
           :confidence  0.8}
          overrides)))

(defn- smell
  ([] (smell {}))
  ([overrides] (merge (os/row->smell (row)) overrides)))

;; =============================================================================
;; o1 — the projection
;; =============================================================================

(deftest row-projects-to-the-closed-variant-and-the-base-smell
  (let [s (os/row->smell (row))]
    (is (m/validate (reg/schema :hive.formula/smell.orphaned-schema) s))
    (is (m/validate (reg/schema :hive.formula/smell) s))
    (is (= :orphaned-schema (:kind s)))
    (is (= schema-text (:schema-text s)) "the satellite's text IS the source")
    (testing "detector-only fields are dropped"
      (is (nil? (:reason s)))
      (is (nil? (:confidence s))))))

(deftest a-row-without-the-satellites-own-coordinates-is-not-a-candidate
  (doseq [[label o] [["no line" {:line nil}]
                     ["no col" {:schema-col nil}]
                     ["no text" {:schema-text ""}]
                     ["no subject" {:subject nil}]
                     ["unknown head" {:schema-head "defn"}]
                     ["no qn" {:qn nil}]
                     ["no file" {:file nil}]]]
    (is (nil? (os/row->smell (row o))) label)))

;; =============================================================================
;; o2 — selection without hydration
;; =============================================================================

(deftest the-row-binds-with-no-fetcher-installed
  (hydrate/unregister-fetcher!)
  (let [sel (rules/select (smell))]
    (is (nil? (hydrate/fetcher)) "nothing to fetch: the subject resolves nowhere")
    (is (= :remove-orphaned-schema (:formula sel)))
    (is (= :orphaned-schema->remove-orphaned-schema (:rule/id sel)))
    (is (= :needs-review (:status sel)))
    (is (= 0.5 (:confidence sel)) "a deletion is proposed, never applied")
    (is (nil? (:reason sel)) "needs-review by CONFIDENCE, not by refusal")
    (is (= {:base-ns  "acme.svc"
            :rewrites [{:qn          target-qn
                        :subject     "gone"
                        :schema-head "=>"
                        :schema-line 88
                        :schema-col  1}]}
           (:bindings sel)))))

(deftest an-fdef-orphan-is-a-candidate-too
  (let [sel (rules/select (smell {:schema-head "fdef"
                                  :schema-text "(s/fdef gone :args (s/cat :x int?))"}))]
    (is (= :needs-review (:status sel)))
    (is (= "fdef" (:schema-head (first (:rewrites (:bindings sel))))))))

;; =============================================================================
;; o3 — the delta
;; =============================================================================

(defn- shipped-entry
  []
  (:ok (registry/parse-entry
        (slurp (io/resource "carto/formulas/remove_orphaned_schema.edn")))))

(defn- plan-of
  [sel]
  (plan/plan (shipped-entry) (select-keys sel [:bindings :mode :facts])))

(deftest the-delta-deletes-the-satellite-by-position
  (let [res   (plan-of (rules/select (smell)))
        delta (:ok res)]
    (is (r/ok? res) (pr-str (:error res)))
    (is (m/validate (reg/schema :hive.formula/delta) delta))
    (is (= [{:op   :delete-form
             :qn   target-qn
             :file target-file
             :at   {:line 88 :col 1}}]
           (:ops delta)))
    (is (= [] (:allowed-new-edges delta)))))

(deftest a-target-that-no-longer-matches-the-index-is-refused
  (testing "the subject moved"
    (is (= :formula/stale-schema-subject
           (:error (plan-of (rules/select (smell {:subject "other"})))))))
  (testing "the head is not a schema form"
    (is (= :formula/not-a-schema-form
           (:error (plan-of (rules/select
                             (smell {:schema-text "(defn gone [x] x)"})))))))
  (testing "the target does not parse"
    (is (= :formula/unparsable-target
           (:error (plan-of (rules/select (smell {:schema-text "(not a form"}))))))))

;; =============================================================================
;; o4 — registry surface
;; =============================================================================

(deftest the-projection-is-registered-not-hardcoded
  (is (= :hive.formula/smell.orphaned-schema
         (get (rules/variants) :orphaned-schema)))
  (is (contains? (rules/binds) :remove-orphaned-schema/orphan->remove-bindings))
  (is (some #(= :orphaned-schema->remove-orphaned-schema (:rule/id %))
            (rules/rules)))
  (is (rewrites/known? :hive.formula.rewrite/remove-orphaned-schema))
  (testing "the entry names the strategy and generates no namespace"
    (let [entry (shipped-entry)]
      (is (= :hive.formula.rewrite/remove-orphaned-schema (:rewrite-fn entry)))
      (is (= [] (get-in entry [:blueprint :nses])))
      (is (= #{:brownfield} (:modes entry)))))
  (testing "the bind-fn is directly addressable and fails closed"
    (is (r/err? (binds/orphan->remove-bindings (dissoc (smell) :schema-text))))
    (is (r/ok? (binds/orphan->remove-bindings (smell))))))
