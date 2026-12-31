;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.retrieval.planner-test
  "Trifecta for the carto retrieval query-planner.

   The property + mutation facets are SYNTHESIZED from the malli schemas by
   hive-schemas.test — no hand-written generator, oracle, or mutant. The schema
   is the single source: tighten schema/QueryPlan and the tests tighten with it.

   Hand-written below only what a schema cannot state:
     - the classification table (which QueryKind a given string maps to)
     - the empirical shaping rules (instruct-strip, bare-symbol expand)
     - the DIP/OCP/LSP contracts (profile swap, rule-chain extension, injected
       search-fn) that keep tools stable across providers."
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.string :as str]
            [hive-schemas.test :as hst]
            [hive-test.mutation :as mut]
            [hive-carto.cartography.retrieval.schema :as schema]
            [hive-carto.cartography.retrieval.profile :as profile]
            [hive-carto.cartography.retrieval.planner :as planner]
            [hive-carto.cartography.retrieval.execute :as execute]))

;; ============================================================================
;; Schema-synthesized — property (+ mutation) generated from the malli schemas
;; ============================================================================

;; THEOREM: every string classifies to a valid QueryKind. Scalar :out ⇒ no
;; schema map-entries to corrupt, so :mutation false (mutation teeth are the
;; classification table + rule-chain tests below).
(hst/deftrifecta-from-schema classify-always-valid-kind
  hive-carto.cartography.retrieval.planner/classify-kind
  {:in       [:string {:min 1}]
   :out      schema/QueryKind
   :mutation false
   :num-tests 300})

;; THEOREM: planning any QueryRequest yields a schema-valid QueryPlan whose
;; cross-field invariants hold — fetch-k over-fetches top-k, the plan's kind is
;; exactly the classification of its text, shaped-text is never blank.
(hst/deftrifecta-from-schema plan-produces-valid-plan
  hive-carto.cartography.retrieval.planner/plan-request
  {:in       schema/QueryRequest
   :out      schema/QueryPlan
   :rel      (fn [in out]
               (and (>= (:fetch-k out) (:top-k out))
                    (= (:kind out) (planner/classify-kind (str (:text in))))
                    ;; shaped-text matches QueryPlan's [:string {:min 1}] contract
                    ;; (length ≥ 1) — a degenerate whitespace query stays length-1.
                    (pos? (count (:shaped-text out)))
                    (<= 0.0 (:threshold out) 1.0)))
   :mutation true
   :num-tests 300})

;; ============================================================================
;; Unit — the classification table (a schema cannot say WHICH kind)
;; ============================================================================

(deftest classify-covers-the-four-kinds
  (testing "a single token is a bare symbol"
    (is (= :bare-symbol (planner/classify-kind "resolve-vector"))))
  (testing "identifier-shaped multi-token is code"
    (is (= :code-tokens (planner/classify-kind "resolve-vector add-entry embedder"))))
  (testing "question / function words mark natural language"
    (is (= :natural-language (planner/classify-kind "how does the store embed a snippet"))))
  (testing "plain multi-word with no code shape is a phrase"
    (is (= :phrase (planner/classify-kind "user authentication flow")))))

(deftest classify-rule-order-is-the-contract
  (testing "single-token wins over code shape — a lone kebab id is bare, not code"
    (is (= :bare-symbol (planner/classify-kind "search-similar"))))
  (testing "nl markers win over code shape when both present"
    (is (= :natural-language (planner/classify-kind "how does resolve-vector work")))))

;; ============================================================================
;; Unit — the empirical shaping rules
;; ============================================================================

(deftest shape-strips-instruct-prefix
  (testing "the profile does not want an instruct prefix — strip an intact wrapper"
    (is (= "how does the store embed"
           (planner/shape-text profile/qwen3-4b-profile :natural-language
                               "Instruct: Retrieve code\nQuery: how does the store embed")))))

(deftest shape-leaves-a-bare-query-alone-when-no-wrapper
  (is (= "how does the store embed"
         (planner/shape-text profile/qwen3-4b-profile :natural-language
                             "how does the store embed"))))

(deftest shape-expands-a-bare-symbol
  (testing "a single kebab symbol gains its de-kebab word tokens"
    (is (= "resolve-vector resolve vector"
           (planner/shape-text profile/qwen3-4b-profile :bare-symbol "resolve-vector"))))
  (testing "a namespaced symbol expands across the slash and dots too"
    (is (= "foo.bar/baz-qux foo bar baz qux"
           (planner/shape-text profile/qwen3-4b-profile :bare-symbol "foo.bar/baz-qux")))))

(deftest shape-is-noop-for-a-plain-phrase
  (is (= "user authentication flow"
         (planner/shape-text profile/qwen3-4b-profile :phrase "user authentication flow"))))

(deftest resolve-threshold-uses-per-kind-then-default
  (is (= 0.42 (planner/resolve-threshold profile/qwen3-4b-profile :bare-symbol)))
  (is (= 0.45 (planner/resolve-threshold profile/qwen3-4b-profile :code-tokens))))

;; ============================================================================
;; Contract — DIP: profile swap changes behaviour, not code (LSP/OCP)
;; ============================================================================

(deftest profile-swap-drives-threshold-not-classification
  (let [strict (-> profile/qwen3-4b-profile
                   (assoc :id :strict-test :default-threshold 0.8)
                   (assoc :thresholds (zipmap [:bare-symbol :code-tokens :natural-language :phrase]
                                              (repeat 0.8))))
        p1 (planner/plan-with-profile profile/qwen3-4b-profile {:text "how does x work"})
        p2 (planner/plan-with-profile strict {:text "how does x work"})]
    (is (= (:kind p1) (:kind p2)) "same text classifies identically under any profile")
    (is (= 0.45 (:threshold p1)))
    (is (= 0.8  (:threshold p2)) "the profile alone moves the relevance floor")
    (is (= :strict-test (:profile-id p2)))))

(deftest classify-is-open-for-extension
  (testing "a new rule composes without touching classify-kind (OCP)"
    (let [force-phrase (reify planner/IQueryKindRule
                         (-kind [_ _ _] :phrase))
          rules        (cons force-phrase planner/default-rules)]
      (is (= :phrase (planner/classify-kind "resolve-vector" rules))
          "the prepended rule wins over the default bare-symbol classification"))))

;; ============================================================================
;; Contract — the executor is provider-agnostic (DIP via injected search-fn)
;; ============================================================================

(deftest execute-applies-relevance-floor-and-trims
  (let [pl        (planner/->planner)
        ;; a store double: ignores the text, returns fixed scored hits
        hits      [{:qn "a" :score 0.90} {:qn "b" :score 0.50}
                   {:qn "c" :score 0.30} {:qn "d" :score 0.46}]
        search-fn (fn [_text _opts] hits)
        {:keys [plan results]} (execute/execute pl search-fn
                                                {:text "resolve-vector add-entry" :limit 2})]
    (is (= :code-tokens (:kind plan)))
    (is (= 0.45 (:threshold plan)))
    (is (= 6 (:fetch-k plan)) "top-k 2 over-fetched 3×")
    (is (= ["a" "b"] (mapv :qn results))
        "drops c (0.30 < 0.45), keeps a/b/d then trims to top-k 2")))

(deftest execute-passes-shaped-text-and-fetch-k-to-the-store
  (let [captured (atom nil)
        search-fn (fn [text opts] (reset! captured {:text text :opts opts}) [])]
    (execute/execute (planner/->planner) search-fn
                     {:text "resolve-vector" :limit 5 :project-ids ["hive"]})
    (is (= "resolve-vector resolve vector" (:text @captured))
        "the store receives the SHAPED query, not the raw symbol")
    (is (= 15 (get-in @captured [:opts :limit])) "limit 5 over-fetched to 15")
    (is (= ["hive"] (get-in @captured [:opts :project-ids])))))

;; ============================================================================
;; Mutation — would the relevance floor actually CATCH a broken filter?
;; ============================================================================

(mut/deftest-mutations threshold-filter-catches-mutants
  hive-carto.cartography.retrieval.execute/threshold-filter
  [["passes everything through — the floor is gone"
    (fn [_thr hits] hits)]
   ["flips the comparison — keeps only what should be dropped"
    (fn [thr hits] (filter #(< (double (or (:score %) 0.0)) (double thr)) hits))]]
  (fn []
    (let [hits [{:score 0.90} {:score 0.20}]]
      (is (= [{:score 0.90}] (execute/threshold-filter 0.45 hits))
          "keeps only hits at or above the threshold"))))
