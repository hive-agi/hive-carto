;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.repository.recursive-test
  "Integration contract for the opt-in IRecursiveTraversal plane
   (CARTO-REPO P5, kanban 20260617123140-... 7186561a).

   `impact` is depth-bounded; `impact-recursive` walks the cap-protected
   transitive caller closure."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-dsl.result :as r]
            [hive-carto.cartography.locator :as loc]
            [hive-carto.cartography.repository :as repo]
            [hive-carto.cartography.slots :as slots]
            [hive-carto.cartography.test-support.mem-slot :as mem-slot]
            [hive-carto.runtime.ports :as ports]))

;; Identity locator: qn resolves to itself as the node-id, so traversal walks
;; the literal :kg-edge/from|to ids written below.
(defrecord IdLocator []
  loc/ILocator
  (resolve-form-location [_ qn _scope]
    (r/ok {:entry-id qn :file "f.clj" :line 1 :col 1})))

(deftest impact-recursive-transitive-vs-bounded
  ;; Runs against an in-memory store installed through runtime.ports. It used
  ;; to `requiring-resolve` hive-mcp's datascript store, so on a cold classpath
  ;; it ERRORED with FileNotFoundException before asserting anything.
  (let [store (mem-slot/create!)
        ;; chain A -dep-> B -dep-> C -dep-> D : D's caller is C, C's is B, B's is A
        edges [{:kg-edge/id "c-d" :kg-edge/from "C" :kg-edge/to "D" :kg-edge/relation :depends-on :kg-edge/scope "s"}
               {:kg-edge/id "b-c" :kg-edge/from "B" :kg-edge/to "C" :kg-edge/relation :depends-on :kg-edge/scope "s"}
               {:kg-edge/id "a-b" :kg-edge/from "A" :kg-edge/to "B" :kg-edge/relation :depends-on :kg-edge/scope "s"}]]
    (try
      (ports/with-ports (mem-slot/port-map store)
        (slots/transact! :recur-test edges)
        (let [rp (repo/->slot-repository :recur-test {:locator (->IdLocator)})]
          (is (satisfies? repo/IRecursiveTraversal rp) "opt-in recursion plane is implemented")
          (testing "bounded impact stops at the requested depth"
            (let [res (repo/impact rp "D" "s" 1)]
              (is (r/ok? res))
              (is (= #{"C"} (set (:reached (:ok res)))) "depth 1 reaches only the direct caller")))
          (testing "impact-recursive returns the transitive caller closure"
            (let [res (repo/impact-recursive rp "D" "s")]
              (is (r/ok? res))
              (is (= #{"C" "B" "A"} (set (:reached (:ok res)))) "transitive closure")
              (is (false? (:truncated? (:ok res))) "small graph not truncated")))))
      (finally (mem-slot/destroy! store)))))
