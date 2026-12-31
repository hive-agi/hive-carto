;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.formulas.repair-schema-arity-test
  "schema-drift -> `:repair-schema-arity`, the first POSITION-addressed
   projection.

   Every earlier formula edits a form it can name. An `(m/=> subj …)`
   satellite has no qn at all — the detector row's `:qn` belongs to the
   SUBJECT — so a qn-addressed rewrite would rewrite the defn instead of the
   schema. This is the suite that pins the `:at` address end to end.

   Contracts pinned here:
   - only the `[:cat …]` grows; head, subject, return schema and formatting
     stay byte-identical
   - the SHRINK direction matches no rule: `:any` is honest, but choosing
     which declared arg type to drop is not
   - `s/fdef` matches no rule either — an `s/cat` takes name/spec PAIRS, and
     inventing an arg name is fabrication
   - the planned op carries `:at`, and `:qn` survives only as the anchor
   - a row whose arity disagrees with the subject's real arglist is refused:
     a stale row must not drive a rewrite"
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-dsl.result :as r]
            [hive-carto.cartography.detectors.schema-drift :as sd]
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

(def ^:private target-qn "acme.svc/handle")
(def ^:private target-file "src/acme/svc.clj")

(def schema-text "(m/=> handle [:=> [:cat :int] :any])")

(def subject-source
  (str "(defn handle\n"
       "  \"Handles.\"\n"
       "  [order amount]\n"
       "  (+ order amount))"))

(defn- row
  ([] (row {}))
  ([overrides]
   (merge {:qn           target-qn
           :file         target-file
           :line         42
           :subject      "handle"
           :schema-arity 1
           :defn-arity   2
           :schema-head  "=>"
           :schema-col   1
           :schema-text  schema-text
           :reason       "schema drift: …"
           :confidence   0.9}
          overrides)))

(defn- smell
  ([] (smell {}))
  ([overrides] (merge (sd/row->smell (row)) overrides)))

(defn- hydrated
  ([] (hydrated (smell)))
  ([s] (hydrate/hydrate s (constantly {:source subject-source
                                       :args   '[order amount]}))))

(use-fixtures :each
  (fn [t] (try (t) (finally (hydrate/unregister-fetcher!)))))

;; =============================================================================
;; s1 — the transform
;; =============================================================================

(deftest the-cat-grows-and-nothing-else-moves
  (is (= "(m/=> handle [:=> [:cat :int :any] :any])"
         (:ok (rewrites/grow-schema-arity schema-text 1))))
  (testing "two placeholders, multi-line, non-:any return"
    (is (= "(m/=> handle\n  [:=> [:cat :int :string :any :any] :boolean])"
           (:ok (rewrites/grow-schema-arity
                 "(m/=> handle\n  [:=> [:cat :int :string] :boolean])" 2)))))
  (testing "an empty :cat is still a :cat"
    (is (= "(m/=> nullary [:=> [:cat :any] :any])"
           (:ok (rewrites/grow-schema-arity "(m/=> nullary [:=> [:cat] :any])" 1)))))
  (testing "an unqualified head and schema properties survive"
    (let [src "(=> handle [:=> {:doc \"x\"} [:cat :int] :any])"]
      (is (str/includes? (:ok (rewrites/grow-schema-arity src 1)) "{:doc \"x\"}")))))

(deftest the-shrink-direction-is-refused
  (doseq [n [-1 0]]
    (is (= :formula/schema-shrink-unsupported
           (:error (rewrites/grow-schema-arity schema-text n)))
        (str "delta " n))))

(deftest a-shape-that-cannot-be-grown-mechanically-is-refused
  (doseq [src ["(m/=> handle [:=> [:catn [:x :int]] :any])"
               "(s/fdef handle :args (s/cat :x int?))"
               "(m/=> handle [:function [:=> [:cat :int] :any]])"
               "(m/=> handle)"
               "not a form ("]]
    (is (= :formula/unsupported-schema-shape
           (:error (rewrites/grow-schema-arity src 1)))
        src)))

;; =============================================================================
;; s2 — the projection and its gates
;; =============================================================================

(deftest row-projects-to-the-closed-variant-and-the-base-smell
  (let [s (sd/row->smell (row))]
    (is (m/validate (reg/schema :hive.formula/smell.schema-drift) s))
    (is (m/validate (reg/schema :hive.formula/smell) s))
    (is (= :schema-drift (:kind s)))
    (is (= [42 1] [(:line s) (:schema-col s)]))
    (is (= schema-text (:schema-text s)))
    (testing "detector-only fields are dropped"
      (is (nil? (:reason s)))
      (is (nil? (:confidence s))))))

(deftest a-row-without-the-satellites-own-coordinates-is-not-a-candidate
  (doseq [[label o] [["no line" {:line nil}]
                     ["no col" {:schema-col nil}]
                     ["no text" {:schema-text "  "}]
                     ["no subject" {:subject nil}]
                     ["unknown head" {:schema-head "defn"}]
                     ["no qn" {:qn nil}]
                     ["no file" {:file nil}]]]
    (is (nil? (sd/row->smell (row o))) label)))

(deftest a-spec-fdef-matches-no-rule
  (is (= :no-match
         (:status (rules/select (hydrated (smell {:schema-head "fdef"
                                                  :schema-text "(s/fdef handle :args (s/cat :x int?))"})))))
      "an s/cat takes name/spec PAIRS — an invented arg name is fabrication"))

(deftest a-schema-that-is-AHEAD-of-its-defn-matches-no-rule
  (is (= :no-match
         (:status (rules/select (hydrated (smell {:schema-arity 3 :defn-arity 2})))))
      "which declared arg type to drop is ambiguous"))

;; =============================================================================
;; s3 — selection
;; =============================================================================

(deftest a-coordinate-only-row-cannot-bind
  (let [sel (rules/select (smell))]
    (is (= :repair-schema-arity (:formula sel)))
    (is (= :needs-review (:status sel)))
    (is (= :formula/insufficient-smell (:reason sel)))))

(deftest the-hydrated-row-binds-and-stays-under-review
  (let [sel (rules/select (hydrated))]
    (is (= :repair-schema-arity (:formula sel)))
    (is (= :schema-drift->repair-schema-arity (:rule/id sel)))
    (is (= :brownfield (:mode sel)))
    (is (= :needs-review (:status sel)))
    (is (= 0.7 (:confidence sel)))
    (is (nil? (:reason sel)) "needs-review by CONFIDENCE, not by refusal")
    (is (= {:base-ns  "acme.svc"
            :rewrites [{:qn           target-qn
                        :schema-text  schema-text
                        :schema-line  42
                        :schema-col   1
                        :schema-arity 1
                        :defn-arity   2}]}
           (:bindings sel)))))

;; =============================================================================
;; s4 — the delta: one POSITION-addressed rewrite, nothing generated
;; =============================================================================

(defn- shipped-entry
  []
  (:ok (registry/parse-entry
        (slurp (io/resource "carto/formulas/repair_schema_arity.edn")))))

(defn- plan-of
  [sel]
  (plan/plan (shipped-entry) (select-keys sel [:bindings :mode :facts])))

(deftest the-delta-addresses-the-satellite-by-position
  (let [res   (plan-of (rules/select (hydrated)))
        delta (:ok res)]
    (is (r/ok? res) (pr-str (:error res)))
    (is (m/validate (reg/schema :hive.formula/delta) delta))
    (is (= 1 (count (:ops delta))))
    (is (= {:op     :rewrite-form
            :qn     target-qn
            :file   target-file
            :source "(m/=> handle [:=> [:cat :int :any] :any])"
            :at     {:line 42 :col 1}}
           (first (:ops delta))))
    (testing "nothing is generated and no edge is claimed"
      (is (empty? (filter #(= :create-ns (:op %)) (:ops delta))))
      (is (= [] (:allowed-new-edges delta))))))

(deftest a-row-that-disagrees-with-the-real-arglist-is-refused
  (let [sel (rules/select
             (hydrate/hydrate (smell {:defn-arity 4})
                              (constantly {:source subject-source
                                           :args   '[order amount]})))
        res (plan-of sel)]
    (is (r/err? res))
    (is (= :formula/stale-arity (:error res)))))

;; =============================================================================
;; s5 — registry surface
;; =============================================================================

(deftest the-projection-is-registered-not-hardcoded
  (is (= :hive.formula/smell.schema-drift (get (rules/variants) :schema-drift)))
  (is (contains? (rules/binds) :repair-schema-arity/drift->repair-bindings))
  (is (some #(= :schema-drift->repair-schema-arity (:rule/id %)) (rules/rules)))
  (is (rewrites/known? :hive.formula.rewrite/repair-schema-arity))
  (testing "the entry names the strategy and generates no namespace"
    (let [entry (shipped-entry)]
      (is (= :hive.formula.rewrite/repair-schema-arity (:rewrite-fn entry)))
      (is (= [] (get-in entry [:blueprint :nses])))
      (is (= #{:brownfield} (:modes entry)))))
  (testing "the bind-fn is directly addressable and fails closed"
    (is (r/err? (binds/drift->repair-bindings (smell))))
    (is (r/ok? (binds/drift->repair-bindings
                (assoc (smell) :source subject-source :args '[order amount]))))))
