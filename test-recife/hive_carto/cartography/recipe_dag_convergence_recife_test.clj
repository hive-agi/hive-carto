;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.recipe-dag-convergence-recife-test
  "Bounded TLA+/TLC model of recipe-DAG convergence: loop-safety for the
   autonomous rewriter.

   The rule set is DERIVED FROM THE LIVE RECIPE REGISTRY, not hand-written.
   `derive-rules` reads every registered data-defined recipe (the ones carrying
   `:match` + `:rewrite`, which is what `recipes.core/run-recipe` dispatches to
   the `data-scan` interpreter) and keeps `[match-head rewrite-head]` as one
   rewrite rule: an application moves a call site's shape from one head to the
   other. Entries whose head is unchanged on both sides -- the two
   `?reader-fn` twins, where only the symbol INSIDE the `#()` moves and the
   shape does not -- are dropped as shape-level no-ops, and the test asserts
   their count so a silent empty derivation cannot pass.

   Scope, stated honestly: code-defined recipes (`:scan-fn`, e.g.
   try-catch-to-hive-dsl) carry a scanner, not a rule, so they contribute no
   edge to this DAG; the properties below therefore cover the rules the
   registry expresses AS RULES. The shape vocabulary is equally registry-
   derived -- a site is a head that some `:match` or `:rewrite` names.

   A code state is a vector of call-site shapes. The rewriter repeatedly applies
   any enabled rule at any site, in any order (TLC explores every interleaving),
   as `carto-editing.recipe/compose-recipes` does sequentially. When no rule is
   enabled the state is a fixpoint and the rewriter stops.

   Safety `no-oscillation`: the rewriter never re-enters a state it has already
   visited, so no A->B->A rewrite cycle exists among the registry's rules.
   Liveness `reaches-fixpoint` (weak fairness): every run reaches a fixpoint.

   The oscillating set adds, for every rule, its inverse `[to from]` -- the
   shape a widening rule takes. Rules run backwards, a pair composes into a
   cycle, and the set must be REFUTED."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.recipes.builtin]
            [hive-carto.cartography.recipes.core :as registry]
            [hive-recife.core :as model-check]
            [recife.core :as r]
            [recife.helpers :as rh]))

(defn- head
  "The head symbol of a rule side, as a keyword: the shape one call site takes.
   `(?reader-fn = nil ?x)` -> `:?reader-fn`; `(System/currentTimeMillis)` ->
   `:System/currentTimeMillis`. Nil for anything that is not a symbol-headed
   seq (a recipe whose side is not a shape)."
  [side]
  (when (and (seq? side) (symbol? (first side)))
    (keyword (first side))))

(defn- rule-of
  "The shape-level rule an entry expresses, or nil when it expresses none."
  [entry]
  (let [from (head (:match entry)) to (head (:rewrite entry))]
    (when (and from to) [from to])))

(def ^:private rule-report
  "Derivation over whatever the registry currently holds: the rules, plus the
   entries carrying a rule and the ones dropped as shape-level no-ops, so the
   counts can be asserted rather than assumed."
  (let [entries  (->> (registry/list-recipes) (keep (comp registry/get-recipe :key)))
        ruled    (keep (fn [e] (when (rule-of e) [(:name e) (rule-of e)])) entries)
        noop?    (fn [[_ [from to]]] (= from to))]
    {:rules      (into #{} (comp (remove noop?) (map second)) ruled)
     :rule-sides (count ruled)
     :no-ops     (into #{} (comp (filter noop?) (map first)) ruled)}))

(def ^:private converging-rules (:rules rule-report))

(def ^:private oscillating-rules
  (into converging-rules (map (fn [[from to]] [to from])) converging-rules))

(def ^:private shapes
  "The shape vocabulary: every head any rule names on either side."
  (into #{} (mapcat identity) converging-rules))

(def ^:private initial-code
  "Two distinct rewritable shapes, so more than one rule is enabled at a time.
   Registry-derived, not named: the two lowest-sorting `:match` heads."
  (->> converging-rules (map first) distinct sort (take 2) vec))

(defn- enabled?
  "True iff some rule in `rules` rewrites some site of `code`."
  [rules code]
  (boolean (some (fn [[from _]] (some #{from} code)) rules)))

(defn- initial-state [rules]
  {::code     initial-code
   ::rules    rules
   ::visited  #{initial-code}
   ::revisit? false
   ::fixpoint false})

(defn- rewrite
  "Apply `rule` at `site` when it matches; record whether the result was
   already visited. At a fixpoint the rewriter marks ::fixpoint and stops.

   A rule whose target is already at the site is a state-level no-op: it is
   skipped rather than reported as a revisit, so the no-op entries dropped
   from the DERIVATION and the ones reachable DURING a run behave alike."
  [{:keys [rule site] :as db}]
  (let [code (::code db)]
    (cond
      (not (enabled? (::rules db) code))
      (-> db (assoc ::fixpoint true) r/done)

      (and (contains? (::rules db) rule) (= (first rule) (get code site)))
      (if (= (second rule) (get code site))
        db
        (let [code' (assoc code site (second rule))]
          (assoc db
                 ::code code'
                 ::revisit? (contains? (::visited db) code')
                 ::visited (conj (::visited db) code'))))

      :else db)))

(r/defproc ^:fair rewriter
  {:procs #{:rewriter}
   :local {:pc ::rewrite}}
  {[::rewrite {:rule oscillating-rules :site #{0 1}}]
   rewrite})

(rh/definvariant no-oscillation
  [db]
  (not (::revisit? db)))

(rh/defproperty reaches-fixpoint
  [db]
  (rh/eventually (::fixpoint db)))

(defn recipe-dag-spec
  "ModelSpec for the registry's own rule set: safety + liveness. Expected :ok."
  []
  {:name       ::recipe-dag-convergence
   :init-state (initial-state converging-rules)
   :components [rewriter no-oscillation reaches-fixpoint]
   :safety     ["no-oscillation"]
   :liveness   ["reaches-fixpoint"]})

(defn- oscillating-spec []
  {:name       ::recipe-dag-oscillation
   :init-state (initial-state oscillating-rules)
   :components [rewriter no-oscillation]
   :safety     ["no-oscillation"]
   :liveness   []})

(deftest the-rule-set-is-derived-from-the-live-registry
  (testing "the derivation is non-empty and comes from registered entries"
    (is (seq converging-rules) (pr-str rule-report))
    (is (= (count (:rules rule-report))
           (count (set (:rules rule-report)))
           (count converging-rules)))
    (is (pos? (:rule-sides rule-report)) (pr-str rule-report))
    (is (<= (count converging-rules) (:rule-sides rule-report))
        "every rule came from an entry, and no entry yields more than one"))
  (testing "the pairs the derivation reports are edges, and shapes spans both sides"
    (is (every? (fn [[from to]] (and (shapes from) (shapes to) (not= from to)))
                converging-rules))
    (is (= (into (set (map first converging-rules)) (map second) converging-rules)
           shapes)))
  (testing "a shape-level no-op is dropped, never kept as a self-edge"
    (is (not-any? (fn [[from to]] (= from to)) converging-rules) (pr-str rule-report))
    (is (pos? (count (:no-ops rule-report)))
        "the registry's `?reader-fn` twins are expected to be dropped here")
    (is (every? #(re-find #"reader-fn" %) (:no-ops rule-report)) (pr-str rule-report)))
  (testing "the start state is two distinct :match heads, so two rules are enabled"
    (is (= 2 (count initial-code)) (pr-str initial-code))
    (is (= initial-code (vec (take 2 (sort (distinct (map first converging-rules))))))
        (pr-str initial-code))))


(deftest converging-recipes-reach-a-fixpoint-without-oscillating
  (let [result (model-check/check! (recipe-dag-spec))]
    (is (= :ok (:status result)) (pr-str result))))

(deftest an-inverse-rule-pair-is-refuted-as-oscillation
  (testing "each registry rule's inverse lets the rewriter revisit a state"
    (let [result (model-check/check! (oscillating-spec))]
      (is (= :fail (:status result)) (pr-str result))
      (is (= :safety (get-in result [:details :counterexample :violation-type]))
          (pr-str result)))))
