;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.formulas.inline-into-caller-test
  "inline-cand -> `:inline-into-caller`, the first repair that spans TWO forms.

   Every projection before this one edits the form its smell names. An inline
   edits the CALLER's body and deletes the CALLEE, so the smell has to ask for
   a second source — that is what `:related-qns` is, and hydration fans out
   over it.

   Contracts pinned here:
   - a call becomes the callee's body with its arglist bound under a `let`, so
     evaluation order and arity survive; a nullary callee inlines bare
   - EVERY call site is inlined, not just the first
   - a callee used anywhere as a VALUE is refused: deleting it would break
     that use, and the substitution cannot express it
   - a recursive callee is refused
   - the caller must be in the callee's OWN namespace, since a `defn-` is not
     reachable from anywhere else
   - the delta is exactly two ops: rewrite the caller, delete the callee"
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-dsl.result :as r]
            [hive-carto.cartography.detectors.inline-cand :as ic]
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

(def ^:private callee-qn "acme.svc/helper")
(def ^:private caller-qn "acme.svc/handle")
(def ^:private target-file "src/acme/svc.clj")

(def callee-source "(defn- helper [x] (inc x))")
(def caller-source "(defn handle [y]\n  (+ (helper y) 1))")

(defn- fetcher-of
  ([] (fetcher-of callee-source caller-source))
  ([callee caller]
   (fn [qn] (condp = qn
              callee-qn {:source callee :args '[x] :file target-file}
              caller-qn {:source caller :args '[y] :file target-file}
              nil))))

(defn- row
  ([] (row {}))
  ([overrides]
   (merge {:qn           callee-qn
           :file         target-file
           :line         10
           :caller-qn    caller-qn
           :caller-count 1
           :loc          1
           :reason       "private with single caller, body 1 line"
           :confidence   0.9}
          overrides)))

(defn- smell
  ([] (smell {}))
  ([overrides] (merge (ic/row->smell (row)) overrides)))

(defn- hydrated
  ([] (hydrated (smell) (fetcher-of)))
  ([s f] (hydrate/hydrate s f)))

(use-fixtures :each
  (fn [t] (try (t) (finally (hydrate/unregister-fetcher!)))))

;; =============================================================================
;; i1 — the substitution
;; =============================================================================

(deftest a-call-becomes-a-let-over-the-body
  (let [out (:ok (rewrites/inline-into-source caller-source "helper" ["x"] "(inc x)"))]
    (is (some? out))
    (is (= '(defn handle [y] (+ (let [x y] (inc x)) 1)) (read-string out))
        "arity and evaluation order survive; the arg expression stays in the
         caller's scope")))

(deftest every-call-site-is-inlined
  (let [out  (:ok (rewrites/inline-into-source
                   "(defn handle [y] (+ (helper y) (helper (* 2 y))))"
                   "helper" ["x"] "(inc x)"))
        form (read-string out)]
    (is (= '(defn handle [y] (+ (let [x y] (inc x)) (let [x (* 2 y)] (inc x))))
           form))
    (is (not (str/includes? out "(helper")) "no call site is left behind")))

(deftest a-nullary-callee-inlines-bare
  (is (= "(System/currentTimeMillis)"
         (rewrites/inlined-form-source [] [] "(System/currentTimeMillis)")))
  (testing "unless its body is several forms — a call site is ONE expression"
    (is (= "(do (a)\n(b))" (rewrites/inlined-form-source [] [] "(a)\n(b)")))))

(deftest a-callee-used-as-a-value-is-refused
  (doseq [src ["(defn handle [xs] (map helper xs))"
               "(defn handle [xs] (let [f helper] (f xs)))"
               "(def handlers {:a helper})"]]
    (is (= :formula/callee-used-as-value
           (:error (rewrites/inline-into-source src "helper" ["x"] "(inc x)")))
        src)))

(deftest a-mismatched-call-and-an-absent-one-are-refused
  (is (= :formula/call-arity-mismatch
         (:error (rewrites/inline-into-source
                  "(defn handle [y] (helper y 2))" "helper" ["x"] "(inc x)"))))
  (is (= :formula/no-call-site
         (:error (rewrites/inline-into-source
                  "(defn handle [y] y)" "helper" ["x"] "(inc x)"))))
  (is (= :formula/unparsable-target
         (:error (rewrites/inline-into-source "(not a form" "helper" ["x"] "(inc x)")))))

;; =============================================================================
;; i2 — hydration over two forms
;; =============================================================================

(deftest the-smell-declares-the-caller-as-a-related-qn
  (let [s (ic/row->smell (row))]
    (is (m/validate (reg/schema :hive.formula/smell.inline-cand) s))
    (is (m/validate (reg/schema :hive.formula/smell) s))
    (is (= [caller-qn] (:related-qns s)))
    (is (nil? (:related s)) "unhydrated: the caller's facts are not there yet")))

(deftest hydration-fills-both-sources
  (let [h (hydrated)]
    (is (= callee-source (:source h)))
    (is (= caller-source (get-in h [:related caller-qn :source])))
    (is (hydrate/related-hydrated? h))
    (testing "and a smell that still owes a related source is NOT hydrated"
      (is (not (hydrate/hydrated? (smell)))))))

(deftest a-row-with-no-single-caller-is-not-a-candidate
  (is (nil? (ic/row->smell (row {:caller-qn nil}))))
  (is (nil? (ic/row->smell (row {:caller-qn "  "}))))
  (is (nil? (ic/row->smell (row {:caller-count 2}))))
  (is (nil? (ic/row->smell (row {:qn nil})))))

;; =============================================================================
;; i3 — selection
;; =============================================================================

(deftest a-caller-outside-the-callees-namespace-matches-no-rule
  (is (= :no-match
         (:status (rules/select
                   (hydrate/hydrate (ic/row->smell (row {:caller-qn "other.ns/handle"}))
                                    (fetcher-of)))))
      "a defn- is unreachable from another ns — such a row describes something
       other than a plain private call"))

(deftest an-unhydrated-smell-cannot-bind
  (let [sel (rules/select (smell))]
    (is (= :inline-into-caller (:formula sel)))
    (is (= :needs-review (:status sel)))
    (is (= :formula/insufficient-smell (:reason sel)))))

(deftest the-hydrated-row-binds-and-stays-under-review
  (let [sel (rules/select (hydrated))]
    (is (= :inline-cand->inline-into-caller (:rule/id sel)))
    (is (= :brownfield (:mode sel)))
    (is (= :needs-review (:status sel)))
    (is (= 0.5 (:confidence sel)) "it deletes code")
    (is (= {:base-ns  "acme.svc"
            :rewrites [{:qn            caller-qn
                        :callee-qn     callee-qn
                        :callee-name   "helper"
                        :callee-file   target-file
                        :callee-source callee-source}]}
           (:bindings sel))
        "the rewrite TARGET is the caller; the callee rides along")))

;; =============================================================================
;; i4 — the delta
;; =============================================================================

(defn- shipped-entry
  []
  (:ok (registry/parse-entry
        (slurp (io/resource "carto/formulas/inline_into_caller.edn")))))

(defn- plan-of
  [sel]
  (plan/plan (shipped-entry) (select-keys sel [:bindings :mode :facts])))

(deftest the-delta-rewrites-the-caller-and-deletes-the-callee
  (let [res   (plan-of (rules/select (hydrated)))
        delta (:ok res)
        [rw del] (:ops delta)]
    (is (r/ok? res) (pr-str (:error res)))
    (is (m/validate (reg/schema :hive.formula/delta) delta))
    (is (= 2 (count (:ops delta))))
    (is (= [:rewrite-form caller-qn target-file] [(:op rw) (:qn rw) (:file rw)]))
    (is (= {:op :delete-form :qn callee-qn :file target-file} del))
    (is (= '(defn handle [y] (+ (let [x y] (inc x)) 1)) (read-string (:source rw))))
    (is (= [] (:allowed-new-edges delta))
        "folding a callee into its only caller removes an edge, never adds one")))

(deftest a-recursive-callee-is-refused
  (let [sel (rules/select
             (hydrated (smell) (fetcher-of "(defn- helper [x] (if (zero? x) 0 (helper (dec x))))"
                                           caller-source)))]
    (is (= :formula/recursive-callee (:error (plan-of sel))))))

(deftest a-callee-the-strategy-cannot-harvest-is-refused
  (testing "multi-arity"
    (is (= :formula/multi-arity-unsupported
           (:error (plan-of (rules/select
                             (hydrated (smell)
                                       (fetcher-of "(defn- helper ([x] x) ([x y] y))"
                                                   caller-source))))))))
  (testing "destructured params"
    (is (= :formula/destructured-args
           (:error (plan-of (rules/select
                             (hydrated (smell)
                                       (fetcher-of "(defn- helper [{:keys [x]}] x)"
                                                   caller-source)))))))))

;; =============================================================================
;; i5 — registry surface
;; =============================================================================

(deftest the-projection-is-registered-not-hardcoded
  (is (= :hive.formula/smell.inline-cand (get (rules/variants) :inline-cand)))
  (is (contains? (rules/binds) :inline-into-caller/inline->caller-bindings))
  (is (some #(= :inline-cand->inline-into-caller (:rule/id %)) (rules/rules)))
  (is (rewrites/known? :hive.formula.rewrite/inline-into-caller))
  (testing "the entry names the strategy and generates no namespace"
    (let [entry (shipped-entry)]
      (is (= :hive.formula.rewrite/inline-into-caller (:rewrite-fn entry)))
      (is (= [] (get-in entry [:blueprint :nses])))
      (is (= #{:brownfield} (:modes entry)))))
  (testing "the bind-fn is directly addressable and fails closed"
    (is (r/err? (binds/inline->caller-bindings (smell))))
    (is (r/ok? (binds/inline->caller-bindings (hydrated))))))
