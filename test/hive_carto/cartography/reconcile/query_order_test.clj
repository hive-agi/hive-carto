;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.reconcile.query-order-test
  "Equivalence gate for the reconcile edge queries' clause reorder.

   The queries used to lead with `[?e :kg-edge/created-by \"cartography\"]`,
   a marker every carto edge carries (~650k on hive-mcp), so the engine
   materialised the whole slot before any scope, tier or date filter ran.
   They now lead with the selective bound attribute and check the marker
   last. A reorder of a conjunctive :where with the SAME clause set must not
   change the answer; this test holds the old clause order verbatim and
   proves the new queries return the identical eid set on a fixture store
   seeded to exercise every filter: two scopes, three tiers, stale and fresh
   stamps, a foreign `created-by`, located and coordinate-less rows."
  (:require [clojure.test :refer [deftest testing is use-fixtures]]
            [hive-carto.cartography.reconcile.edges :as edges]
            [hive-carto.cartography.scan.tier :as tier]
            [hive-carto.cartography.test-support.mem-slot :as mem-slot]))

(def ^:private stale-at #inst "2026-01-01T00:00:00.000-00:00")
(def ^:private cutoff   #inst "2026-06-01T00:00:00.000-00:00")
(def ^:private fresh-at #inst "2026-07-01T00:00:00.000-00:00")

(def ^:dynamic *store* nil)

(defn- with-store [run]
  (let [store (mem-slot/create!)]
    (try (binding [*store* store] (run))
         (finally (mem-slot/destroy! store)))))

(use-fixtures :each with-store)

;; =============================================================================
;; The queries as they were before the reorder — the reference answers.
;; =============================================================================

(def ^:private old-full-scope-q
  '[:find ?e
    :in $ ?scope ?cutoff [?source-type ...]
    :where
    [?e :kg-edge/created-by "cartography"]
    [?e :kg-edge/scope ?scope]
    [?e :kg-edge/source-type ?source-type]
    [?e :kg-edge/last-verified ?lv]
    [(.before ^java.util.Date ?lv ?cutoff)]])

(def ^:private old-files-q
  '[:find ?e
    :in $ ?scope ?cutoff [?from ...] [?source-type ...]
    :where
    [?e :kg-edge/created-by "cartography"]
    [?e :kg-edge/scope ?scope]
    [?e :kg-edge/from ?from]
    [?e :kg-edge/source-type ?source-type]
    [?e :kg-edge/last-verified ?lv]
    [(.before ^java.util.Date ?lv ?cutoff)]])

(def ^:private old-from-nodes-q
  '[:find ?e
    :in $ ?scope [?node ...]
    :where
    [?e :kg-edge/created-by "cartography"]
    [?e :kg-edge/scope ?scope]
    [?e :kg-edge/from ?node]])

(def ^:private old-to-nodes-q
  '[:find ?e
    :in $ ?scope [?node ...]
    :where
    [?e :kg-edge/created-by "cartography"]
    [?e :kg-edge/scope ?scope]
    [?e :kg-edge/to ?node]])

(def ^:private old-legacy-aggregate-ids-q
  '[:find ?e
    :in $ ?scope [?edge-id ...]
    :where
    [?e :kg-edge/created-by "cartography"]
    [?e :kg-edge/scope ?scope]
    [?e :kg-edge/id ?edge-id]])

(def ^:private old-legacy-located-aggregate-q
  '[:find ?e
    :in $ ?scope [[?to ?relation ?source-type ?file ?line] ...]
    :where
    [?e :kg-edge/created-by "cartography"]
    [?e :kg-edge/scope ?scope]
    [?e :kg-edge/to ?to]
    [?e :kg-edge/relation ?relation]
    [?e :kg-edge/source-type ?source-type]
    [?e :kg-edge/file ?file]
    [?e :kg-edge/line ?line]
    (not [?e :kg-edge/col _])])

;; =============================================================================
;; Fixture: the full cross product of every attribute a filter reads.
;; =============================================================================

(def ^:private scopes      ["scope-a" "scope-b"])
(def ^:private creators    ["cartography" "memory"])
(def ^:private source-types [:automated :cbm-static :runtime])
(def ^:private stamps      [stale-at fresh-at])
(def ^:private nodes       ["n1" "n2" "n3"])

(defn- fixture-rows []
  (for [scope scopes, cb creators, st source-types, lv stamps,
        from nodes, to nodes, located? [true false]
        :when (not= from to)]
    (let [id (str scope "|" cb "|" (name st) "|" (.getTime ^java.util.Date lv)
                  "|" from "|" to "|" located?)]
      (cond-> {:kg-edge/id            id
               :kg-edge/scope         scope
               :kg-edge/created-by    cb
               :kg-edge/source-type   st
               :kg-edge/last-verified lv
               :kg-edge/from          from
               :kg-edge/to            to
               :kg-edge/relation      :depends-on
               :kg-edge/file          (str from ".clj")
               :kg-edge/line          7}
        located? (assoc :kg-edge/col 3)))))

(defn- seed! []
  (let [rows (vec (fixture-rows))]
    (mem-slot/transact! *store* rows)
    rows))

(defn- run [q & inputs]
  (set (apply mem-slot/q *store* q inputs)))

(defn- same-answer
  "Run old and new query on identical inputs; return [old new]."
  [old-q new-q & inputs]
  [(apply run old-q inputs) (apply run new-q inputs)])

(defn- q-of [sym] @(ns-resolve 'hive-carto.cartography.reconcile.edges sym))

;; =============================================================================
;; The gate
;; =============================================================================

(deftest fixture-exercises-every-filter
  (let [rows (seed!)]
    (is (= 288 (count rows)))
    (is (= 288 (count (run '[:find ?e :where [?e :kg-edge/id _]]))))))

(deftest full-scope-q-is-equivalent
  (seed!)
  (doseq [scope scopes
          tiers [(vec tier/clojure-tier) [:cbm-static] [:automated :runtime]]]
    (testing (str scope " " tiers)
      (let [[old new] (same-answer old-full-scope-q (q-of 'full-scope-q)
                                   scope cutoff tiers)]
        (is (seq old) "the fixture yields candidates, so equality is not vacuous")
        (is (= old new))))))

(deftest files-q-is-equivalent
  (seed!)
  (doseq [scope scopes
          froms [["n1"] ["n1" "n3"] nodes ["absent"]]]
    (testing (str scope " " froms)
      (let [[old new] (same-answer old-files-q (q-of 'files-q)
                                   scope cutoff froms (vec tier/clojure-tier))]
        (is (= old new))))))

(deftest node-queries-are-equivalent
  (seed!)
  (doseq [scope scopes, ids [["n2"] ["n1" "n3"] ["absent"]]]
    (testing (str scope " " ids)
      (let [[of nf] (same-answer old-from-nodes-q (q-of 'from-nodes-q) scope ids)
            [ot nt] (same-answer old-to-nodes-q (q-of 'to-nodes-q) scope ids)]
        (is (= of nf))
        (is (= ot nt))))))

(deftest legacy-queries-are-equivalent
  (let [rows (seed!)
        ids  (mapv :kg-edge/id (take-nth 5 rows))]
    (doseq [scope scopes]
      (testing (str "ids " scope)
        (let [[old new] (same-answer old-legacy-aggregate-ids-q
                                     (q-of 'legacy-aggregate-ids-q) scope ids)]
          (is (seq old))
          (is (= old new))))
      (testing (str "located " scope)
        (let [sels [["n2" :depends-on :automated "n1.clj" 7]
                    ["n1" :depends-on :cbm-static "n3.clj" 7]
                    ["n3" :depends-on :runtime "n1.clj" 99]]
              [old new] (same-answer old-legacy-located-aggregate-q
                                     (q-of 'legacy-located-aggregate-q) scope sels)]
          (is (seq old))
          (is (= old new)))))))

(deftest public-sweep-still-retracts-the-reference-set
  (seed!)
  (let [expected (count (run old-full-scope-q "scope-a" cutoff
                             (vec tier/clojure-tier)))
        bridges  (mem-slot/bridges *store*)
        out      (edges/sweep-full-scope! "scope-a" cutoff bridges)]
    (is (pos? expected))
    (is (= expected (:retracted out)))
    (is (empty? (run old-full-scope-q "scope-a" cutoff (vec tier/clojure-tier))))
    (testing "the other scope and the foreign creator are untouched"
      (is (seq (run old-full-scope-q "scope-b" cutoff (vec tier/clojure-tier))))
      (is (= 144 (count (run '[:find ?e :where [?e :kg-edge/scope "scope-b"]])))))))
