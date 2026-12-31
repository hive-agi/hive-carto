;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.reconcile.tier-guard-test
  "Regression: a Clojure scan's mark-and-sweep must not retract edges it
   never had the chance to re-stamp.

   Every carto edge — Clojure, polyglot, runtime-trace — is written through
   `scan.edge/->kg-edge-tx`, which stamps `:kg-edge/created-by
   \"cartography\"`. The timestamp sweep used to key on that marker alone, so
   a completed Clojure scan retracted every foreign-tier edge in the scope:
   they were never candidates for re-stamping, so they always looked stale.
   Live proof was 90 `:cbm-static` Go edges wiped from hive-mcp-cli by one
   `carto scan`; `:runtime` trace edges were the second, quieter victim.

   These tests run against a REAL datalog store (the `mem-slot` test store)
   rather than a bridge that records calls, because the fix lives in the
   datalog itself. A stub that records query inputs cannot tell you the
   `?source-type` clause actually discriminates. The store is reached only
   through `mem-slot`'s port surface, so the test names no engine."
  (:require [clojure.test :refer [deftest testing is use-fixtures]]
            [hive-carto.cartography.reconcile :as reconcile]
            [hive-carto.cartography.scan.edge :as edge]
            [hive-carto.cartography.scan.polyglot.promote :as promote]
            [hive-carto.cartography.scan.tier :as tier]
            [hive-carto.cartography.test-support.mem-slot :as mem-slot]))

(def ^:private scope "tier-guard-scope")

(def ^:private stale-at  #inst "2026-01-01T00:00:00.000-00:00")
(def ^:private cutoff    #inst "2026-06-01T00:00:00.000-00:00")
(def ^:private fresh-at  #inst "2026-07-01T00:00:00.000-00:00")

(def ^:dynamic *store* nil)

(defn- with-store [run]
  (let [store (mem-slot/create!)]
    (try (binding [*store* store] (run))
         (finally (mem-slot/destroy! store)))))

(use-fixtures :each with-store)

(defn- bridges [] (mem-slot/bridges *store*))

(defn- seed!
  "Transact `edge-maps` at `now`, through the same projection production uses."
  [now edge-maps]
  (mem-slot/transact! *store* (mapv #(edge/->kg-edge-tx now scope %) edge-maps)))

(defn- live-source-types
  "The multiset of `:kg-edge/source-type` still in the store."
  []
  (frequencies
   (mapv first (mem-slot/q *store*
                           '[:find ?st :in $ ?scope :where
                             [?e :kg-edge/scope ?scope]
                             [?e :kg-edge/source-type ?st]]
                           scope))))

;; =============================================================================
;; The producers, called for real — so the tier vocabulary cannot drift away
;; from what the engines actually stamp.
;; =============================================================================

(def ^:private clojure-edge
  "A Clojure-tier call edge, shaped as scan's collectors emit it."
  {:from "id-a" :to "id-b" :relation :depends-on
   :source-type :automated :confidence 0.95})

(def ^:private polyglot-edge
  "Built by the real polyglot promoter, not hand-written: if the promoter
   ever changes how it stamps provenance, this test moves with it."
  (promote/lang-edge->carto-edge
   :cbm
   {"pkg/Caller" "id-go-a" "pkg/Callee" "id-go-b"}
   {:from "pkg/Caller" :to "pkg/Callee" :rel :calls :line 12 :confidence 0.8}))

(def ^:private runtime-edge
  "A runtime-trace observation edge (runtime-trace/snapshot->edge-maps shape)."
  {:from "id-a" :to "id-b" :relation :runtime-call
   :source-type :runtime :confidence 0.7})

(deftest producers-still-stamp-the-tiers-this-guard-assumes
  (testing "the polyglot promoter stamps the provider tier, derived not literal"
    (is (= :cbm-static (:source-type polyglot-edge)))
    (is (= :cbm-static (tier/provider-source-type :cbm))))
  (testing "foreign tiers are outside the Clojure sweep set"
    (is (tier/foreign-to-clojure-tier? :cbm-static))
    (is (tier/foreign-to-clojure-tier? :runtime))
    (is (not (tier/foreign-to-clojure-tier? :automated))))
  (testing "an unrecognised source-type reads as foreign, never as sweepable"
    (is (tier/foreign-to-clojure-tier? :some-future-engine))))

;; =============================================================================
;; The regression itself
;; =============================================================================

(deftest clojure-sweep-spares-foreign-tiers
  (seed! stale-at [clojure-edge polyglot-edge runtime-edge])
  (testing "all three tiers are in the store, all older than the cutoff"
    (is (= {:automated 1 :cbm-static 1 :runtime 1} (live-source-types))))
  (let [out (reconcile/sweep-full-scope! scope cutoff (bridges))]
    (testing "only the Clojure-tier edge is retracted"
      (is (= 1 (:retracted out)))
      (is (= {:cbm-static 1 :runtime 1} (live-source-types))
          "polyglot + runtime edges survive a completed Clojure scan"))))

(deftest clojure-sweep-still-reaps-its-own-orphans
  (seed! stale-at [clojure-edge])
  (seed! fresh-at [(assoc clojure-edge :to "id-c")])
  (let [out (reconcile/sweep-full-scope! scope cutoff (bridges))]
    (testing "the tier guard did not neuter the sweep it was added to protect"
      (is (= 1 (:retracted out)) "the stale Clojure edge is still reaped")
      (is (= {:automated 1} (live-source-types)) "the re-stamped one survives"))))

(deftest a-provider-sweeps-only-its-own-tier
  (seed! stale-at [clojure-edge polyglot-edge runtime-edge])
  (let [out (reconcile/sweep-full-scope! scope cutoff (bridges) (tier/provider-tier :cbm))]
    (testing "scan-polyglot's future reaper reaches its edges and no others"
      (is (= 1 (:retracted out)))
      (is (= {:automated 1 :runtime 1} (live-source-types))))))

(deftest files-sweep-is-tier-guarded-too
  (testing "an incremental rescan of a form does not wipe that form's foreign edges"
    (seed! stale-at [clojure-edge
                     (assoc polyglot-edge :from "id-a")
                     runtime-edge])
    (let [out (reconcile/sweep-files! scope ["id-a"] cutoff (bridges))]
      (is (= 1 (:retracted out)) "only the Clojure-tier edge out of id-a")
      (is (= {:cbm-static 1 :runtime 1} (live-source-types))))))

(deftest clojure-sweep-reaps-stale-protocol-structural-edges
  (let [protocol-edge {:from "id-proto" :to "id-method" :relation :contains
                       :source-type :protocol-structural :confidence 1.0}]
    (testing "the Clojure tier owns the protocol :contains edges it stamps"
      (is (contains? tier/clojure-tier :protocol-structural))
      (is (not (tier/foreign-to-clojure-tier? :protocol-structural))))
    (testing "a stale protocol edge is swept, a foreign one is spared"
      (seed! stale-at [protocol-edge polyglot-edge])
      (is (= {:protocol-structural 1 :cbm-static 1} (live-source-types)))
      (let [out (reconcile/sweep-full-scope! scope cutoff (bridges))]
        (is (= 1 (:retracted out)))
        (is (= {:cbm-static 1} (live-source-types)))))))

(deftest empty-tier-set-never-queries
  (testing "an engine with no declared tier retracts nothing, rather than everything"
    (seed! stale-at [clojure-edge polyglot-edge])
    (let [out (reconcile/sweep-full-scope! scope cutoff (bridges) #{})]
      (is (= 0 (:retracted out)))
      (is (= :empty-tier-set (:reason out)))
      (is (= {:automated 1 :cbm-static 1} (live-source-types))))))
