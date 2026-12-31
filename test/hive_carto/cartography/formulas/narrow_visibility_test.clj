;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.formulas.narrow-visibility-test
  "api-bloat -> `:narrow-visibility`, the second Class-B smell projection and
   the first formula that GENERATES NOTHING.

   Its blueprint declares no namespace at all: the whole product is one
   in-place rewrite. That is the shape every pure-repair prior needs, so this
   suite pins it as a contract rather than an accident.

   Contracts pinned here:
   - `defn` -> `defn-`, `def` -> `def ^:private`, and NOTHING else about the
     form changes — docstring, metadata, arglist and body stay byte-identical
   - an already-private form is refused, not re-privatised
   - a DOCUMENTED public def matches no rule: a docstring is a standing API
     claim, so no patch is proposed for it
   - the delta carries exactly one op and no new edge — narrowing visibility
     cannot introduce a dependency"
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-dsl.result :as r]
            [hive-carto.cartography.detectors.api-bloat :as ab]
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

(def defn-source
  (str "(defn helper\n"
       "  [x y]\n"
       "  (+ x y))"))

(def def-source
  (str "(def config\n"
       "  {:retries 3})"))

(def ^:private target-qn "acme.svc.core/helper")
(def ^:private target-file "src/acme/svc/core.clj")

(defn- row
  ([] (row {}))
  ([overrides]
   (merge {:qn           target-qn
           :file         target-file
           :line         9
           :reason       "public surface used only inside its own ns"
           :confidence   0.9
           :caller-count 3
           :docstring?   false
           :form-type    "defn"}
          overrides)))

(defn- smell
  ([] (smell {}))
  ([overrides] (merge (ab/row->smell (row)) overrides)))

(defn- hydrated
  ([] (hydrated defn-source))
  ([source] (hydrate/hydrate (smell) (constantly {:source source}))))

(use-fixtures :each
  (fn [t] (try (t) (finally (hydrate/unregister-fetcher!)))))

;; =============================================================================
;; n1 — the transform itself
;; =============================================================================

(deftest defn-becomes-defn-dash
  (let [res (rewrites/privatize-source defn-source)]
    (is (r/ok? res))
    (is (= "(defn- helper\n  [x y]\n  (+ x y))" (:ok res)))))

(deftest def-gains-a-private-tag
  (let [res (rewrites/privatize-source def-source)]
    (is (r/ok? res))
    (is (= "(def ^:private config\n  {:retries 3})" (:ok res)))))

(deftest nothing-but-the-visibility-token-moves
  (testing "docstring, metadata and body survive a flip byte-for-byte"
    (let [src (str "(defn ^{:added \"0.2\"} handle\n"
                   "  \"Doc with (parens) and \\\"quotes\\\".\"\n"
                   "  {:malli/schema :any}\n"
                   "  [a b]\n"
                   "  ;; a comment that must survive\n"
                   "  (let [z (+ a b)]\n"
                   "    #_(dead branch)\n"
                   "    z))")
          out (:ok (rewrites/privatize-source src))]
      (is (some? out))
      (is (= (str/replace-first src "(defn " "(defn- ") out))
      (testing "including the comment and the uneval"
        (is (str/includes? out ";; a comment that must survive"))
        (is (str/includes? out "#_(dead branch)"))))))

(deftest an-already-private-form-is-refused
  (doseq [src ["(defn- helper [x] x)"
               "(defn ^:private helper [x] x)"
               "(defn ^{:private true} helper [x] x)"
               "(def ^:private config 1)"]]
    (let [res (rewrites/privatize-source src)]
      (is (r/err? res) src)
      (is (= :formula/already-private (:error res)) src))))

(deftest a-form-that-is-not-a-def-is-refused
  (doseq [src ["(defmulti handle :kind)"
               "(defprotocol P (m [this]))"
               "(let [x 1] x)"
               "not-a-form ("]]
    (is (= :formula/unsupported-def-form
           (:error (rewrites/privatize-source src)))
        src)))

;; =============================================================================
;; n2 — the projection and its gate
;; =============================================================================

(deftest row-projects-to-the-closed-variant-and-the-base-smell
  (let [s (ab/row->smell (row))]
    (is (m/validate (reg/schema :hive.formula/smell.api-bloat) s))
    (is (m/validate (reg/schema :hive.formula/smell) s))
    (is (= :api-bloat (:kind s)))
    (is (= "defn" (:form-type s)))
    (is (false? (:docstring? s)))
    (is (= 3 (:caller-count s)))
    (testing "detector-only fields are dropped"
      (is (nil? (:reason s)))
      (is (nil? (:confidence s))))))

(deftest a-form-type-that-cannot-be-narrowed-is-not-a-candidate
  (is (nil? (ab/row->smell (row {:form-type "defmulti"}))))
  (is (nil? (ab/row->smell (row {:form-type nil}))))
  (is (nil? (ab/row->smell (row {:qn nil}))))
  (is (nil? (ab/row->smell (row {:file nil})))))

(deftest a-documented-public-def-matches-no-rule
  (let [sel (rules/select (hydrate/hydrate (smell {:docstring? true})
                                           (constantly {:source defn-source})))]
    (is (= :no-match (:status sel))
        "a docstring is a standing API claim — propose nothing")))

(deftest a-malformed-api-bloat-smell-is-refused-before-any-rule
  (let [sel (rules/select (assoc (smell) :form-type "defmulti"))]
    (is (= :needs-review (:status sel)))
    (is (= :formula/invalid-smell (:reason sel)))))

;; =============================================================================
;; n3 — selection
;; =============================================================================

(deftest a-coordinate-only-row-cannot-bind
  (let [sel (rules/select (smell))]
    (is (= :narrow-visibility (:formula sel)))
    (is (= :needs-review (:status sel)))
    (is (= :formula/insufficient-smell (:reason sel)))))

(deftest the-hydrated-row-binds-and-stays-under-review
  (let [sel (rules/select (hydrated))]
    (is (= :narrow-visibility (:formula sel)))
    (is (= :api-bloat->narrow-visibility (:rule/id sel)))
    (is (= :brownfield (:mode sel)))
    (is (= :needs-review (:status sel)))
    (is (= 0.7 (:confidence sel)))
    (is (nil? (:reason sel)) "needs-review by CONFIDENCE, not by refusal")
    (is (= {:base-ns "acme.svc.core" :rewrites [{:qn target-qn}]}
           (:bindings sel)))))

;; =============================================================================
;; n4 — the delta: one op, nothing generated
;; =============================================================================

(defn- shipped-entry
  []
  (:ok (registry/parse-entry
        (slurp (io/resource "carto/formulas/narrow_visibility.edn")))))

(defn- plan-of
  [sel]
  (plan/plan (shipped-entry) (select-keys sel [:bindings :mode :facts])))

(deftest the-delta-is-exactly-one-in-place-rewrite
  (let [res   (plan-of (rules/select (hydrated)))
        delta (:ok res)]
    (is (r/ok? res) (pr-str (:error res)))
    (is (m/validate (reg/schema :hive.formula/delta) delta))
    (is (= 1 (count (:ops delta))))
    (is (= {:op     :rewrite-form
            :qn     target-qn
            :file   target-file
            :source "(defn- helper\n  [x y]\n  (+ x y))"}
           (first (:ops delta))))
    (testing "nothing is generated and no edge is claimed"
      (is (empty? (filter #(= :create-ns (:op %)) (:ops delta))))
      (is (= [] (:allowed-new-edges delta))))))

(deftest a-def-target-plans-the-private-tag
  (let [sel (rules/select (hydrate/hydrate (smell {:form-type "def"})
                                           (constantly {:source def-source})))]
    (is (= "(def ^:private config\n  {:retries 3})"
           (:source (first (:ops (:ok (plan-of sel)))))))))

(deftest an-already-private-target-is-the-strategys-refusal
  (let [sel (rules/select (hydrate/hydrate
                           (smell)
                           (constantly {:source "(defn- helper [x] x)"})))
        res (plan-of sel)]
    (is (r/err? res))
    (is (= :formula/already-private (:error res)))))

;; =============================================================================
;; n5 — registry surface
;; =============================================================================

(deftest the-projection-is-registered-not-hardcoded
  (is (= :hive.formula/smell.api-bloat (get (rules/variants) :api-bloat)))
  (is (contains? (rules/binds) :narrow-visibility/bloat->private-bindings))
  (is (some #(= :api-bloat->narrow-visibility (:rule/id %)) (rules/rules)))
  (is (rewrites/known? :hive.formula.rewrite/narrow-visibility))
  (testing "the entry names the strategy and generates no namespace"
    (let [entry (shipped-entry)]
      (is (= :hive.formula.rewrite/narrow-visibility (:rewrite-fn entry)))
      (is (= [] (get-in entry [:blueprint :nses])))
      (is (= #{:brownfield} (:modes entry)))))
  (testing "the bind-fn is directly addressable and fails closed"
    (is (r/err? (binds/bloat->private-bindings (smell))))
    (is (r/ok? (binds/bloat->private-bindings
                (assoc (smell) :source defn-source))))))
