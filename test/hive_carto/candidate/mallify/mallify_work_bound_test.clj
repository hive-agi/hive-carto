;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.candidate.mallify.mallify-work-bound-test
  "COV-TOOL-MALLIFY regression: the work a mallify preview does is BOUNDED.

   Measured 2026-10-29 in the host JVM (scope hive-mcp, paths
   src/hive_mcp/events, top 3): the call timed out at 116 s. The cost came
   from two places, and neither one fed the answer:
     1. the density queue asked the KG caller layer once for EVERY fn, already
        contracted ones included (an N+1: 227 KG reads for 62 owing rows);
     2. resolve-ctx for :action/install-contract built `tier/ns-tiers` cold, a
        whole-scope enumerate plus edge batch (~15 s), for a verb whose only
        law is behaviour-preserved.
   These tests count the calls, so the bound holds without timing anything.
   Trifecta: example (deftest), property (defspec), mutation guard (a lookup
   that throws on the rows the gate must skip)."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-carto.artisan.action-algebra.action :as action]
            [hive-carto.artisan.action-algebra.resolve-ctx :as rc]
            [hive-carto.artisan.action-algebra.tier :as tier]
            [hive-carto.artisan.carto.read :as cq]
            [hive-carto.artisan.carto.plan.resolve-qns :as rqns]
            [hive-carto.candidate.contract-density :as density]))

;; ---------------------------------------------------------------------------
;; 1. density: the caller layer is asked only for rows that owe a contract
;; ---------------------------------------------------------------------------

(defn- source-of
  "A namespace with `n-owing` bare defns and `n-contracted` defns that carry
   an `m/=>` satellite in the same file."
  [n-owing n-contracted]
  (str "(ns t.bound (:require [malli.core :as m]))\n"
       (str/join "\n" (for [i (range n-owing)] (str "(defn owe" i " [x] x)")))
       "\n"
       (str/join "\n" (for [i (range n-contracted)]
                        (str "(defn ok" i " [x] x)\n(m/=> ok" i " [:=> [:cat :int] :int])")))))

(defn- counting-fn [calls] (fn [qn] (swap! calls conj qn) 3))

(deftest caller-layer-skips-contracted-rows
  (let [calls (atom [])
        rows  (density/source-rows "f.clj" (source-of 2 3) (counting-fn calls))]
    (testing "every form is still reported"
      (is (= 5 (count rows))))
    (testing "only the owing rows were looked up"
      (is (= ["t.bound/owe0" "t.bound/owe1"] (sort @calls))))
    (testing "an owing row is still scored; a contracted row is unobserved, not zero"
      (is (= 3 (:density/caller-count (first (filter #(= "t.bound/owe0" (:density/qn %)) rows)))))
      (is (every? nil? (map :density/caller-count
                            (filter #(str/includes? (:density/qn %) "/ok") rows)))))
    (testing "the ranked queue is the same set, with scores"
      (is (= ["t.bound/owe0" "t.bound/owe1"] (mapv :density/qn (density/rank rows))))
      (is (every? #(= 4 (:density/blocking-score %)) (density/rank rows))))))

(defspec caller-lookups-equal-owing-rows 30
  (prop/for-all [owing (gen/choose 0 12) contracted (gen/choose 0 12)]
    (let [calls (atom [])]
      (density/source-rows "f.clj" (source-of owing contracted) (counting-fn calls))
      (= owing (count @calls)))))

(deftest contracted-rows-never-reach-the-caller-layer
  (testing "mutation guard: without the gate, every contracted row is a lookup"
    (let [calls (atom 0)
          f (fn [qn] (swap! calls inc)
              (if (str/includes? qn "/ok") (throw (ex-info "contracted row looked up" {})) 1))]
      (density/source-rows "f.clj" (source-of 1 4) f)
      (is (= 1 @calls)))))

(deftest inferred-rows-are-still-scored
  (testing "a declared?-ranked queue keeps inferred rows as owing, so they keep their caller count"
    (let [calls (atom [])
          src (str "(ns t.inf (:require [malli.core :as m]))\n(defn g [x] x)\n"
                   "(m/=> g [:=> {:provenance/kind :inferred-static :provenance/source \"t\"} [:cat :int] :int])")
          rows (density/source-rows "f.clj" src (counting-fn calls))]
      (is (= :inferred (:density/provenance (first rows))))
      (is (= ["t.inf/g"] @calls))
      (is (= 3 (:density/caller-count (first rows)))))))

;; ---------------------------------------------------------------------------
;; 2. resolve-ctx: install-contract never builds the scope tier map
;; ---------------------------------------------------------------------------

(def ^:private subject "t.bound/owe0")
(def ^:private text "(defn owe0 [x] x)")

(defn- resolve-with-counted-tiers [verb]
  (let [tier-calls (atom 0)]
    (with-redefs [cq/carto-definition (fn [_] [{:file "/tmp/t/bound.clj" :content text}])
                  cq/carto-callers    (fn [_] [])
                  cq/carto-callees    (fn [_] [])
                  tier/ns-tiers       (fn [_] (swap! tier-calls inc) {"t.bound" 0})
                  rqns/resolve-qn     (fn [q _ & _] {:qn q :file "/tmp/t/bound.clj" :line 1
                                                     :form-text text :entry-id nil})]
      {:ctx   (rc/resolve-ctx {:qn subject :scope "bound-fixture" :verb verb})
       :calls @tier-calls})))

(deftest install-contract-skips-ns-tiers
  (let [{:keys [ctx calls]} (resolve-with-counted-tiers :action/install-contract)]
    (is (zero? calls) "a cold ns-tiers is a whole-scope scan; install-contract has no tier law")
    (is (not (contains? (:ctx/missing ctx) :tier))
        ":tier is not a fact install-contract needs, so it is not reported missing")))

(deftest tier-verbs-still-build-ns-tiers
  (testing "move-form arms the tier laws, so it still asks for the map"
    (is (= 1 (:calls (resolve-with-counted-tiers :action/move-form))))))

(deftest install-contract-arms-no-tier-law
  (testing "the premise of the skip: if install-contract gains a tier law, this fails first"
    (let [laws (set (action/laws-for {:adt/variant :action/install-contract}))]
      (is (not (contains? laws action/law-effect-flows-inward)))
      (is (not (contains? laws action/law-deps-flow-inward))))))
