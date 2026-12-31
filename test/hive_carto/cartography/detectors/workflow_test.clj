;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.detectors.workflow-test
  "Tests for the :workflow detector (source-embedded HWF2 workflow -> verbs).

   Three layers of coverage:
     1. Registry roundtrip — loading the ns registers :workflow with a
        valid :run-fn under the core registry.
     2. Pure predicates — short-name, method-verb?, self-constructor?.
     3. Pure extraction/aggregation — method-verbs-in-source (rewrite-clj
        parse) and rows->candidates over synthetic reference rows, asserting
        canonical row shape, dedup, confidence band by :via, sort order.

   Hermetic: no carto store, no live nREPL — exercises only pure fns and the
   in-process registry."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-carto.cartography.detectors.core :as core]
            [hive-carto.cartography.detectors.workflow :as wf]))

;; =============================================================================
;; 1. Registry roundtrip
;; =============================================================================

(deftest registers-under-core
  (testing "loading the ns self-registers :workflow with a callable run-fn"
    (let [entry (core/get-detector :workflow)]
      (is (some? entry))
      (is (var? (:run-fn entry)))
      (is (fn? @(:run-fn entry)))
      (is (= "workflow" (:name entry)))
      (is (contains? (:footprint entry) :params-keys)))
    (testing "surfaces in list-detectors"
      (is (some #(= "workflow" (:name %)) (core/list-detectors))))))

(deftest run-fn-tolerates-missing-scope
  (testing "nil / blank scope -> empty vector, never throws"
    (is (= [] (wf/run-fn {:scope nil})))
    (is (= [] (wf/run-fn {:scope "   "})))
    (is (= [] (wf/run-fn {})))))

;; =============================================================================
;; 2. Pure predicates
;; =============================================================================

(deftest short-name-splits-on-last-slash
  (is (= "c" (wf/short-name "a.b/c")))
  (is (= "forge-belt*" (wf/short-name "hive-workflows.ir.ops/forge-belt*")))
  (is (= "x" (wf/short-name "x")))
  (is (= "x" (wf/short-name 'x))))

(deftest method-verb?-only-method-ns-keywords
  (is (true?  (wf/method-verb? :method/forge-belt)))
  (is (true?  (wf/method-verb? :method/saa)))
  (is (false? (wf/method-verb? :other/forge-belt)))
  (is (false? (wf/method-verb? :forge-belt)))
  (is (false? (wf/method-verb? "method/forge-belt")))
  (is (false? (wf/method-verb? nil))))

(deftest self-constructor?-excludes-lib-defs
  (is (true?  (wf/self-constructor? "hive-workflows.ir/forge-belt*")))
  (is (true?  (wf/self-constructor? "hive-spi.workflow.ast/call*")))
  (is (true?  (wf/self-constructor? "x/seq*")))
  (is (false? (wf/self-constructor? "my.app/nightly-workflow")))
  (is (false? (wf/self-constructor? "my.app/build"))))

;; =============================================================================
;; 3. Pure extraction — method-verbs-in-source (rewrite-clj)
;; =============================================================================

(deftest method-verbs-in-source-extraction
  (testing "extracts :method/* keyword literals from a call* form"
    (is (= #{:method/forge-belt}
           (wf/method-verbs-in-source "(call* {:verb :method/forge-belt :goal \"x\"})"))))
  (testing "collects multiple distinct verbs"
    (is (= #{:method/forge-belt :method/saa}
           (wf/method-verbs-in-source
            "(seq* {} (call* {:verb :method/forge-belt}) (call* {:verb :method/saa}))"))))
  (testing "ignores non-method keywords"
    (is (= #{} (wf/method-verbs-in-source "(call* {:verb :other/thing :k :v})"))))
  (testing "nil / blank / unreadable -> empty set, never throws"
    (is (= #{} (wf/method-verbs-in-source nil)))
    (is (= #{} (wf/method-verbs-in-source "")))
    (is (= #{} (wf/method-verbs-in-source "((((")))))

;; =============================================================================
;; 3b. Pure aggregation — rows->candidates
;; =============================================================================

(def ^:private sample-rows
  [{:caller-qn "app/wf-a" :file "a.clj" :line 10 :verb :method/forge-belt :via :combinator}
   {:caller-qn "app/wf-a" :file "a.clj" :line 10 :verb :method/forge-belt :via :combinator} ;; dup
   {:caller-qn "app/wf-b" :file "b.clj" :line 20 :verb :method/saa        :via :call*}])

(deftest rows->candidates-shape-and-dedup
  (let [out (wf/rows->candidates sample-rows)]
    (testing "dedups (caller-qn, verb) pairs"
      (is (= 2 (count out))))
    (testing "every row carries the five mandatory keys + :verb"
      (is (every? #(every? % [:qn :file :line :reason :confidence :verb]) out)))
    (testing "confidence band: call* literal 0.7 > combinator 0.6"
      (let [by-qn (into {} (map (juxt :qn identity)) out)]
        (is (= 0.7 (get-in by-qn ["app/wf-b" :confidence])))
        (is (= 0.6 (get-in by-qn ["app/wf-a" :confidence])))))
    (testing "sorted by confidence DESC"
      (is (= (sort-by :confidence > out) out)))
    (testing "reason names the verb and the via"
      (is (re-find #":method/saa" (:reason (get (into {} (map (juxt :qn identity)) out) "app/wf-b"))))))
  (testing "empty input -> empty output"
    (is (= [] (wf/rows->candidates [])))))
