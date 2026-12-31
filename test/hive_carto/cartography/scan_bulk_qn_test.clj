;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan-bulk-qn-test
  "Trifecta tests for bulk qn→entry-id resolution.

   Rewrite of resolve-existing-snippet-ids: instead of one query per qn
   (limit 200, linear filter — quadratic on large rescans), group qns
   by namespace and issue ONE query per ns with a qn-index built in a
   single pass.

   Facets:
   - Unit:     (a) N qns across K namespaces issue exactly K queries,
               (b) missing qns are absent from the result map.
   - Mutation: equivalence vs legacy per-qn impl — same {qn→id} map
               for the same simulated store.
   - Property: totality — bulk resolver returns a map for any non-empty
               qn-set without throwing.

   No backend IO — all queries run against an in-memory store stub."
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.test.check.clojure-test :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [clojure.string :as str]
            [hive-carto.cartography.scan.snippet-fanout :as fanout]
            [hive-weave.gate :as gate]))
;; Note: hive-carto.cartography.scan is loaded on first call via
;; requiring-resolve; no compile-time require so the test namespace loads
;; cleanly during the RED phase (before the var exists).

;; =============================================================================
;; Private var refs
;; =============================================================================

(defn- resolve-existing-snippet-ids*
  "Bulk resolver under test: (fn [query-fn qn-set project-id] -> {qn→id}).
   Resolved lazily so the test namespace loads even if the var is absent
   (RED phase) — the per-test call will then throw a clear error."
  [& args]
  (apply (requiring-resolve
           'hive-carto.cartography.scan.snippet-index/resolve-existing-snippet-ids*)
         args))

;; =============================================================================
;; In-memory store stub
;; =============================================================================

(defn- qn-tag [qn] (str "qn:" qn))
(defn- ns-tag [ns-name] (str "ns:" ns-name))

(defn- ns-of-qn [qn]
  (when-let [idx (str/last-index-of qn "/")]
    (subs qn 0 idx)))

(defn- entry-for
  "Build a mock carto entry for a qn with a given id."
  [qn id]
  {:id id
   :tags ["carto" (ns-tag (ns-of-qn qn)) (qn-tag qn)]
   :project-id "pid"})

(defn- store->query-fn
  "Build a query-fn over an in-memory store of entries.
   Filters by :tags (all-of) + :project-id. Counts calls in `calls-atom`."
  [store calls-atom]
  (fn [{:keys [tags project-id]}]
    (swap! calls-atom conj {:tags tags :project-id project-id})
    (filterv
      (fn [entry]
        (and (or (nil? project-id) (= project-id (:project-id entry)))
             (every? (set (:tags entry)) tags)))
      store)))

;; Legacy per-qn impl (equivalence oracle) — mirrors the old behavior
;; but works against our stub query-fn (not against carto-facade).
(defn- legacy-per-qn
  "Reference implementation: one query-fn call per qn, linear filter."
  [query-fn qn-set project-id]
  (reduce
    (fn [acc qn]
      (if-let [ns-name (ns-of-qn qn)]
        (let [entries (query-fn {:tags ["carto" (ns-tag ns-name)]
                                 :project-id project-id})
              match   (first (filter #(some #{(qn-tag qn)} (:tags %)) entries))]
          (if-let [eid (:id match)]
            (assoc acc qn eid)
            acc))
        acc))
    {}
    qn-set))

;; =============================================================================
;; Unit: K queries for K namespaces
;; =============================================================================

(deftest bulk-resolver-issues-one-query-per-namespace
  (testing "N qns across K namespaces issue exactly K queries"
    (let [qns    #{"a.ns/f" "a.ns/g" "a.ns/h"      ; 3 in a.ns
                   "b.ns/x" "b.ns/y"                 ; 2 in b.ns
                   "c.ns/z"                          ; 1 in c.ns
                   "d.ns/p" "d.ns/q" "d.ns/r" "d.ns/s"}  ; 4 in d.ns
          store  (mapv (fn [qn] (entry-for qn (str "id-" qn))) qns)
          calls  (atom [])
          qfn    (store->query-fn store calls)
          _      (resolve-existing-snippet-ids* qfn qns "pid")
          queried-ns (->> @calls
                          (keep (fn [c]
                                  (some #(when (str/starts-with? % "ns:") %)
                                        (:tags c))))
                          set)]
      (is (= 4 (count @calls))
          "exactly K narrow queries for K distinct namespaces")
      (is (= #{"ns:a.ns" "ns:b.ns" "ns:c.ns" "ns:d.ns"} queried-ns)
          "one query per distinct namespace"))))

(defn- recording-slow-query-fn
  "A recording port: answers like `store->query-fn` after `delay-ms`, and
   records each call's [ns-tag start-ms end-ms] in `spans`."
  [store spans delay-ms]
  (let [inner (store->query-fn store (atom []))]
    (fn [{:keys [tags] :as q}]
      (let [t0  (System/currentTimeMillis)
            _   (Thread/sleep (long delay-ms))
            out (inner q)]
        (swap! spans conj [(some #(when (str/starts-with? % "ns:") %) tags)
                           t0 (System/currentTimeMillis)])
        out))))

(deftest gated-fan-out-overlaps-the-per-namespace-queries
  (testing "24 namespaces: one narrow query each, run concurrently under the gate, legacy's map"
    (let [nss     (map #(str "fix.ns" %) (range 24))
          qns     (set (for [n nss f ["a" "b" "c"]] (str n "/" f)))
          indexed (set (take 50 (sort qns)))
          foreign {:id "foreign" :project-id "other"
                   :tags ["carto" "ns:fix.ns0" "qn:fix.ns0/a"]}
          store   (conj (mapv #(entry-for % (str "id-" %)) indexed) foreign)
          spans   (atom [])
          g       (gate/gate {:name "test-vector-gate" :permits 6 :timeout-ms 5000})
          bulk    (resolve-existing-snippet-ids* (recording-slow-query-fn store spans 40)
                                                 qns "pid"
                                                 {:fan-out (fanout/gated-fan-out g)})
          legacy  (legacy-per-qn (store->query-fn store (atom [])) qns "pid")
          ;; sweep line: most queries in flight at one instant (an end at t
          ;; sorts before a start at t, so touching spans do not count)
          peak    (->> @spans
                       (mapcat (fn [[_ s e]] [[s 1] [e -1]]))
                       (sort-by (juxt first second))
                       (reductions (fn [n [_ d]] (+ n d)) 0)
                       (apply max))]
      (is (= legacy bulk) "identical {qn→id} to the per-namespace resolver")
      (is (= 50 (count bulk)))
      (is (= 24 (count @spans)) "one query per distinct namespace")
      (is (= 24 (count (set (map first @spans)))) "no namespace is queried twice")
      (is (> peak 1) "the queries overlap in time")
      (is (<= peak 6) "the gate bounds how many run at once"))))


(deftest bulk-resolver-zero-queries-for-empty-set
  (testing "empty qn-set → zero queries"
    (let [calls (atom [])
          qfn   (store->query-fn [] calls)
          out   (resolve-existing-snippet-ids* qfn #{} "pid")]
      (is (= {} out))
      (is (zero? (count @calls))))))

;; =============================================================================
;; Unit: missing qns are absent
;; =============================================================================

(deftest bulk-resolver-missing-qns-absent
  (testing "qns with no store entry are missing from the result"
    (let [present #{"a.ns/f" "a.ns/g"}
          missing #{"a.ns/h" "b.ns/x"}          ; no entries in store
          all-qns (into present missing)
          store   (mapv (fn [qn] (entry-for qn (str "id-" qn))) present)
          calls   (atom [])
          qfn     (store->query-fn store calls)
          out     (resolve-existing-snippet-ids* qfn all-qns "pid")]
      (is (= {"a.ns/f" "id-a.ns/f"
              "a.ns/g" "id-a.ns/g"} out)
          "only present qns are resolved; missing qns are absent")
      (is (every? #(not (contains? out %)) missing)
          "no missing qn leaks into result"))))

;; =============================================================================
;; Mutation: equivalence with legacy per-qn impl
;; =============================================================================

(deftest bulk-resolver-equivalent-to-per-qn-impl
  (testing "bulk resolver returns same {qn→id} map as legacy per-qn impl"
    (let [qns   #{"a.ns/f" "a.ns/g" "b.ns/h" "c.ns/i" "c.ns/j"}
          store (mapv (fn [qn] (entry-for qn (str "id-" qn))) qns)
          qfn-bulk   (store->query-fn store (atom []))
          qfn-legacy (store->query-fn store (atom []))
          bulk   (resolve-existing-snippet-ids* qfn-bulk qns "pid")
          legacy (legacy-per-qn qfn-legacy qns "pid")]
      (is (= legacy bulk)
          "bulk and per-qn impls produce identical {qn→id} maps"))))

(deftest bulk-resolver-equivalent-with-partial-store
  (testing "bulk ≡ legacy when store is missing some qns"
    (let [indexed #{"a.ns/f" "b.ns/g"}
          asked   (into indexed #{"a.ns/orphan" "z.ns/nothing"})
          store   (mapv (fn [qn] (entry-for qn (str "id-" qn))) indexed)
          bulk    (resolve-existing-snippet-ids*
                    (store->query-fn store (atom [])) asked "pid")
          legacy  (legacy-per-qn
                    (store->query-fn store (atom [])) asked "pid")]
      (is (= legacy bulk)))))

;; =============================================================================
;; Property: totality — never throws, always returns a map
;; =============================================================================

(def ^:private gen-qn
  (gen/let [ns-name (gen/elements ["a.ns" "b.ns" "c.deep.ns" "d" "e.x"])
            fn-name (gen/elements ["foo" "bar" "baz" "qux" "h"])]
    (str ns-name "/" fn-name)))

(def ^:private gen-qn-set
  (gen/fmap set (gen/vector gen-qn 0 25)))

(tc/defspec bulk-resolver-totality 50
  ;; Property: for any qn-set, bulk resolver returns a map, never throws.
  (prop/for-all
    [qn-set gen-qn-set]
    (let [store (mapv (fn [qn] (entry-for qn (str "id-" qn))) qn-set)
          qfn   (store->query-fn store (atom []))
          out   (resolve-existing-snippet-ids* qfn qn-set "pid")]
      (map? out))))

(tc/defspec bulk-resolver-result-is-subset-of-qn-set 50
  ;; Property: every key in the result is in the input qn-set.
  (prop/for-all
    [qn-set gen-qn-set]
    (let [store (mapv (fn [qn] (entry-for qn (str "id-" qn))) qn-set)
          qfn   (store->query-fn store (atom []))
          out   (resolve-existing-snippet-ids* qfn qn-set "pid")]
      (every? qn-set (keys out)))))

(tc/defspec bulk-resolver-equivalence-property 50
  ;; Property: bulk ≡ legacy per-qn for any qn-set with any store subset.
  (prop/for-all
    [qn-set     gen-qn-set
     index-frac (gen/choose 0 100)]
    (let [all-qns  (vec qn-set)
          cutoff   (int (* (/ index-frac 100.0) (count all-qns)))
          indexed  (set (take cutoff all-qns))
          store    (mapv (fn [qn] (entry-for qn (str "id-" qn))) indexed)
          bulk     (resolve-existing-snippet-ids*
                     (store->query-fn store (atom [])) qn-set "pid")
          legacy   (legacy-per-qn
                     (store->query-fn store (atom [])) qn-set "pid")]
      (= legacy bulk))))
