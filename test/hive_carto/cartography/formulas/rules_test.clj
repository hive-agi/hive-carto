;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.formulas.rules-test
  "W5 smell->formula rule-chain + auto-select: pure parse, projection,
   selection gating, loader teeth, and the self-driving dogfood
   (source -> detector -> smell -> select -> plan) with no hand-cut facts."
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.java.io :as io]
            [malli.core :as m]
            [hive-dsl.result :as r]
            [hive-spi.schema.registry :as sreg]
            [hive-carto.cartography.formulas.schema]
            [hive-carto.cartography.formulas.rules :as rules]
            [hive-carto.cartography.formulas.binds :as binds]
            [hive-carto.cartography.formulas.emit :as emit]
            [hive-carto.cartography.formulas.plan :as plan]
            [hive-carto.cartography.formulas.registry :as freg]
            [hive-carto.cartography.detectors.case-ladder :as cl]))

;; =============================================================================
;; Fixtures — a synthetic case-ladder fn + its ns form (no live systems)
;; =============================================================================

(def fn-src
  (str "(defn- provider-available?\n"
       "  \"doc\"\n"
       "  [spec]\n"
       "  (case (:impl spec)\n"
       "    :ollama true\n"
       "    :openrouter (some? (cfg/secret :openrouter))\n"
       "    :openai (some? (cfg/secret :openai))\n"
       "    false))"))

(def ns-src
  (str "(ns acme.svc\n"
       "  (:require [acme.cfg :as cfg]\n"
       "            [clojure.string :as str]\n"
       "            [unused.lib :as u]))"))

(def qn "acme.svc/provider-available?")

(defn- row [] (cl/source->row {:qn qn :file "src/acme/svc.clj" :line 10
                               :source fn-src
                               :requires (cl/ns-source->requires ns-src)}))

;; =============================================================================
;; parse-ladder / detector projection
;; =============================================================================

(deftest parse-ladder-extracts-kind-dispatch
  (let [l (cl/parse-ladder fn-src)]
    (is (= :impl (:dispatch-key l)))
    (is (= 'spec (:subject l)))
    (is (= [:ollama :openrouter :openai] (:variant-keys l)))
    (is (true? (:has-default? l)))
    (is (= 3 (:branch-count l)))
    (is (= '[spec] (:args l)))))

(deftest parse-ladder-ignores-non-kind-case
  (testing "a bare-symbol case dispatch is not a :kind ladder"
    (is (nil? (cl/parse-ladder "(defn f [x] (case x 1 :a 2 :b :c))"))))
  (testing "no case at all"
    (is (nil? (cl/parse-ladder "(defn f [x] (+ x 1))")))))

(deftest row-projects-to-closed-smell
  (let [smell (cl/row->smell (row))]
    (is (m/validate (sreg/schema :hive.formula/smell) smell))
    (is (= :case-ladder (:kind smell)))
    (is (nil? (:reason smell)) "smell drops detector-only :reason")
    (is (nil? (:confidence smell)) "smell drops detector-only :confidence")
    (is (= [{:ns "acme.cfg" :as "cfg"} {:ns "clojure.string" :as "str"}
            {:ns "unused.lib" :as "u"}]
           (:requires smell)))))

(deftest ns-source->requires-parses-specs
  (is (= [{:ns "acme.cfg" :as "cfg"} {:ns "clojure.string" :as "str"}
          {:ns "unused.lib" :as "u"}]
         (cl/ns-source->requires ns-src)))
  (is (= [] (cl/ns-source->requires "(ns x)"))))

;; =============================================================================
;; select — gating + OCP fold
;; =============================================================================

(deftest select-auto-selects-confident-ladder
  (let [sel (rules/select (cl/row->smell (row)))]
    (is (= :auto-select (:status sel)))
    (is (= :multi-dispatch (:formula sel)))
    (is (= :case-ladder->multi-dispatch (:rule/id sel)))
    (is (= :brownfield (:mode sel)))
    (is (m/validate (sreg/schema :hive.formula/selection) sel))))

(deftest select-gates-below-threshold
  (testing "raising threshold above the rule confidence -> needs-review, still bound"
    (let [sel (rules/select (cl/row->smell (row)) {:threshold 0.9})]
      (is (= :needs-review (:status sel)))
      (is (some? (:bindings sel))))))

(deftest select-no-match-for-non-ladder
  (is (= :no-match (:status (rules/select {:kind :case-ladder :qn "a/b" :file "f"})))))

(deftest select-needs-review-on-insufficient-bind
  (testing "rule matches but the bind-fn can't derive bindings -> needs-review"
    (let [sel (rules/select {:kind :case-ladder :qn "a/b" :file "f"
                             :dispatch-key :k :variant-keys [:x :y] :branch-count 2})]
      (is (= :needs-review (:status sel)))
      (is (= :formula/insufficient-smell (:reason sel))))))

(deftest select-is-pure-under-injection
  (testing "no matching rule in an empty injected chain"
    (is (= :no-match
           (:status (rules/select (cl/row->smell (row))
                                  {:rule-chain [] :pred-table {} :bind-table {}}))))))

(deftest hydrate-dispatches-by-registered-kind
  (let [kind ::test-smell
        smell {:kind kind :qn "acme.svc/f"}
        unknown (assoc smell :kind ::unknown-smell)]
    (try
      (is (= kind (rules/register-hydrator! kind #(assoc % :hydrated? true))))
      (is (= (assoc smell :hydrated? true) (rules/hydrate smell)))
      (is (identical? unknown (rules/hydrate unknown)))
      (is (identical? smell (rules/hydrate smell {})))
      (finally (rules/unregister-hydrator! kind)))
    (is (identical? smell (rules/hydrate smell)))))

;; =============================================================================
;; validate-rule — loader teeth
;; =============================================================================

(deftest validate-rule-teeth
  (testing "unknown pred is refused"
    (is (r/err? (rules/validate-rule
                 {:rule/id :r :when [:no-such-pred] :formula :f
                  :bind-fn :multi-dispatch/ladder->bindings :confidence 0.8}
                 {}))))
  (testing "unknown bind-fn is refused"
    (is (r/err? (rules/validate-rule
                 {:rule/id :r :when [:smell/has-dispatch-key] :formula :f
                  :bind-fn :no-such-bind :confidence 0.8}
                 {}))))
  (testing "the built-in rule validates"
    (is (r/ok? (rules/validate-rule binds/default-multi-dispatch-rule {})))))

;; =============================================================================
;; emit/requires-used-in — no unused leak
;; =============================================================================

(deftest requires-used-in-filters-to-referenced
  (let [reqs [{:ns "acme.cfg" :as "cfg"} {:ns "unused.lib" :as "u"}
              {:ns "x.y" :refer ["foo"]}]]
    (is (= [{:ns "acme.cfg" :as "cfg"}]
           (emit/requires-used-in reqs "(some? (cfg/secret :k))")))
    (is (= [{:ns "x.y" :refer ["foo"]}]
           (emit/requires-used-in reqs "(foo 1)")))))

;; =============================================================================
;; Dogfood — full self-driving spine, no hand-cut facts
;; =============================================================================

(deftest self-driving-source-to-delta
  (let [smell (cl/row->smell (row))
        sel   (rules/select smell)
        entry (:ok (freg/parse-entry
                    (slurp (io/resource "carto/formulas/multi_dispatch.edn"))))
        d     (plan/plan entry {:bindings (:bindings sel)
                                :mode (:mode sel)
                                :facts (:facts sel)})]
    (is (= :auto-select (:status sel)))
    (is (r/ok? d) (pr-str d))
    (let [ops     (:ops (:ok d))
          op-set  (set (map :op ops))
          methods (->> ops (filter #(= (str (get-in sel [:bindings :base-ns]) ".methods")
                                       (:ns %)))
                       first :source)
          rewrite (->> ops (filter #(= :rewrite-form (:op %))) first :source)]
      (testing "delta lowers to create-ns + add-require + rewrite-form"
        (is (contains? op-set :create-ns))
        (is (contains? op-set :add-require))
        (is (contains? op-set :rewrite-form)))
      (testing "harvested branch bodies ride into methods with their alias"
        (is (re-find #"cfg/secret" methods))
        (is (re-find #"acme.cfg :as cfg" methods)))
      (testing "unused ns requires do not leak into methods"
        (is (not (re-find #"unused.lib" methods)))
        (is (not (re-find #"clojure.string" methods))))
      (testing "rewrite delegates onto the port, preserving defn- visibility"
        (is (clojure.string/starts-with? (clojure.string/trim rewrite) "(defn-"))
        (is (re-find #"multi/provider-available" rewrite))))))
