;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.structural.graph-test
  "Tarjan SCC + longest-path tiering, pinned at the shared leaf.

   Two fixtures drive the graph algebra and every consumer that used to
   carry its own copy: the cycle-detect detector, the action-algebra tier
   producer and the relocation wave stratifier. Each consumer now delegates
   to the leaf, so agreement is EXACT rather than merely order-free."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-carto.structural.graph :as graph]
            [hive-carto.relocate.core.wave :as wave]
            [hive-carto.cartography.detectors.cycle-detect :as cd]
            [hive-carto.artisan.action-algebra.tier :as tier]))

;; ---------------------------------------------------------------------------
;; fixtures
;; ---------------------------------------------------------------------------

(def chain
  "Acyclic weighted ns-adjacency: ui -> core -> {io, util}, io -> util."
  {"app.ui"   {"app.core" 2}
   "app.core" {"app.util" 1 "app.io" 3}
   "app.io"   {"app.util" 1}
   "app.util" {}})

(def tangle
  "Weighted ns-adjacency holding one 2-cycle (a <-> b) plus a caller c."
  {"a" {"b" 1}
   "b" {"a" 1}
   "c" {"a" 1}})

(defn- scc-sets
  "SCC vectors as a set of sets — the order-free view of a partition."
  [sccs]
  (set (map set sccs)))

(defn- unweighted
  "Weighted adjacency `{from {to w}}` -> unweighted `{from [to ...]}`."
  [w-adj]
  (update-vals w-adj (comp vec sort keys)))

;; ---------------------------------------------------------------------------
;; leaf algebra
;; ---------------------------------------------------------------------------

(deftest find-sccs-empty
  (testing "empty adjacency partitions into nothing"
    (is (= [] (graph/find-sccs {})))))

(deftest find-sccs-dag-is-all-singletons
  (testing "an acyclic graph yields one singleton SCC per node"
    (is (= #{#{"app.ui"} #{"app.core"} #{"app.io"} #{"app.util"}}
           (scc-sets (graph/find-sccs (unweighted chain)))))))

(deftest find-sccs-collapses-the-cycle
  (testing "a mutual pair is one SCC; its caller stays a singleton"
    (is (= #{#{"a" "b"} #{"c"}}
           (scc-sets (graph/find-sccs (unweighted tangle)))))))

(deftest tiers-are-longest-path-to-sink
  (testing "sink is tier 0; a caller is one past its deepest callee"
    (is (= {"app.util" 0 "app.io" 1 "app.core" 2 "app.ui" 3}
           (graph/tiers-from-adjacency chain)))))

(deftest tiers-condense-a-cycle-to-one-tier
  (testing "cycle members share a tier rather than paradox"
    (is (= {"a" 0 "b" 0 "c" 1}
           (graph/tiers-from-adjacency tangle)))))

;; ---------------------------------------------------------------------------
;; duplication witnesses — every copy answers identically
;; ---------------------------------------------------------------------------

(deftest cycle-detect-find-sccs-agrees
  (testing "the detector's public var delegates to the leaf, answer for answer"
    (is (= (graph/find-sccs (unweighted tangle))
           (cd/find-sccs (unweighted tangle))))
    (is (= (graph/find-sccs (unweighted chain))
           (cd/find-sccs (unweighted chain))))
    (is (= [] (cd/find-sccs {})))))

(deftest tier-tiers-from-adjacency-agrees
  (testing "the action-algebra tier producer delegates to the leaf"
    (is (= (graph/tiers-from-adjacency chain)
           (tier/tiers-from-adjacency chain)))
    (is (= (graph/tiers-from-adjacency tangle)
           (tier/tiers-from-adjacency tangle)))
    (is (= {"a" 0 "b" 0 "c" 1} (tier/tiers-from-adjacency tangle)))))

(deftest wave-partition-rides-the-same-tiering
  (testing "relocation waves are the tier map; cycles are reported, not broken"
    (let [{:keys [waves cycles]} (wave/partition-waves tangle)]
      (is (= {"a" 0 "b" 0 "c" 1} waves))
      (is (= [["a" "b"]] cycles)))))
