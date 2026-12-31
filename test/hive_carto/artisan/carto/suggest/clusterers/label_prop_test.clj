;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.suggest.clusterers.label-prop-test
  "Unit coverage for the :label-propagation clusterer.

   The synthetic fixture reproduces the failure mode that motivated the
   clusterer (kanban 20260722130005): a CONNECTED call graph (hub calls
   into every cohort, so connected-components collapses to one blob) whose
   forms nevertheless carry two distinct role vocabularies and sit in two
   distinct file regions. A seam-aware clusterer must recover the cohorts."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.artisan.carto.suggest.protocols :as p]
            [hive-carto.artisan.carto.suggest.clusterers.label-prop :as lp]))

;;; ============================================================================
;;; Fixture: connected monolith, two role cohorts
;;; ============================================================================

(def ^:private persist-cohort
  ["m/persist-state!" "m/persist-and-stamp!" "m/hydrate-state!" "m/persist-lock"])

(def ^:private verify-cohort
  ["m/verify-backend!" "m/verify-startup!" "m/verify-flag?" "m/clear-verify-flag!"])

(def ^:private hub "m/dispatch")

(def ^:private monolith
  "Hub calls one member of each cohort -> whole graph is ONE component.
   Intra-cohort call edges + line layout + shared name tokens define the seams."
  {:nodes (into #{hub} (concat persist-cohort verify-cohort))
   :edges #{[hub "m/persist-state!"] [hub "m/verify-backend!"]
            ["m/persist-state!" "m/persist-and-stamp!"]
            ["m/persist-and-stamp!" "m/hydrate-state!"]
            ["m/verify-backend!" "m/verify-startup!"]
            ["m/verify-startup!" "m/verify-guard"]}
   :lines (into {}
                (map-indexed (fn [i qn] [qn (inc (* 10 i))]))
                (concat persist-cohort [hub] verify-cohort))})

(defn- clusterer [] (p/make-clusterer {:type :label-propagation}))

;;; ============================================================================
;;; Pure helpers
;;; ============================================================================

(deftest name-tokens-strips-decoration-and-splits
  (is (= #{"mark" "scheduled"} (lp/name-tokens "my.ns/mark-scheduled!")))
  (is (= #{"scan" "running"} (lp/name-tokens "my.ns/scan-running?")))
  (is (= #{"x"} (lp/name-tokens "x"))))

(deftest jaccard-basics
  (is (== 0.0 (lp/jaccard #{} #{"a"})))
  (is (== 1.0 (lp/jaccard #{"a" "b"} #{"a" "b"})))
  (is (== 0.5 (lp/jaccard #{"a" "b" "c"} #{"a" "b" "d"} (constantly 1.0)))))

(deftest idf-weighted-jaccard-discounts-common-tokens
  (let [idf {"handle" 0.01 "persist" 2.0 "state" 1.5}
        common-only (lp/jaccard #{"handle" "persist"} #{"handle" "state"} idf)
        rare-shared (lp/jaccard #{"handle" "persist"} #{"other" "persist"} idf)]
    (is (< common-only 0.01)
        "overlap on a corpus-frequent token contributes almost nothing")
    (is (> rare-shared 0.3)
        "overlap on a rare role token binds strongly; unknown tokens weigh 1.0")))

(deftest composite-weights-layers-accumulate
  (let [w (lp/composite-weights #{"m/a-x" "m/a-y" "m/b-z"}
                                #{["m/a-x" "m/a-y"]}
                                {"m/a-x" 1 "m/a-y" 10 "m/b-z" 20}
                                {})]
    (testing "call edge + shared token + adjacency all land on [a-x a-y]"
      (is (> (get w ["m/a-x" "m/a-y"]) 1.0)))
    (testing "self-pairs never appear"
      (is (not-any? (fn [[[u v] _]] (= u v)) w)))
    (testing "pair keys are ordered u < v"
      (is (every? (fn [[[u v] _]] (neg? (compare u v))) w)))))

(deftest propagate-is-deterministic
  (let [pw  (lp/composite-weights (:nodes monolith) (:edges monolith) (:lines monolith) {})
        adj (reduce (fn [acc [[u v] w]]
                      (-> acc (assoc-in [u v] w) (assoc-in [v u] w)))
                    (into {} (map (fn [n] [n {}])) (:nodes monolith))
                    pw)
        runs (repeatedly 5 #(lp/propagate (:nodes monolith) adj 20))]
    (is (apply = runs) "same input -> identical labeling every run")))

;;; ============================================================================
;;; Clustering behavior
;;; ============================================================================

(deftest splits-connected-monolith-into-role-cohorts
  (let [clusters (p/cluster (clusterer) monolith {:min-size 3 :max-size 6})
        cohort-of (fn [members]
                    (some (fn [c] (when (some c members) c)) clusters))
        pc (cohort-of persist-cohort)
        vc (cohort-of verify-cohort)]
    (is (>= (count clusters) 2) "the single component must split")
    (is (some? pc) "persist cohort recovered")
    (is (some? vc) "verify cohort recovered")
    (is (not= pc vc) "cohorts land in different clusters")
    (testing "cohorts are not cross-contaminated"
      (is (empty? (filter pc verify-cohort)))
      (is (empty? (filter vc persist-cohort))))))

(deftest min-size-drops-small-clusters
  (let [clusters (p/cluster (clusterer) monolith {:min-size 4 :max-size 6})]
    (is (every? #(>= (count %) 4) clusters))))

(deftest max-size-never-emits-oversized
  (let [clusters (p/cluster (clusterer) monolith {:min-size 1 :max-size 3})]
    (is (every? #(<= (count %) 3) clusters))))

(deftest empty-graph-yields-no-clusters
  (is (= [] (p/cluster (clusterer) {:nodes #{} :edges #{} :lines {}}
                       {:min-size 3 :max-size 12}))))

(deftest lines-key-optional
  (let [clusters (p/cluster (clusterer)
                            (dissoc monolith :lines)
                            {:min-size 3 :max-size 6})]
    (is (sequential? clusters) "absent :lines degrades gracefully")))
