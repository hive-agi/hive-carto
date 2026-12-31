;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.reconcile-trifecta-test
  "Trifecta tests for mark-and-sweep edge reconcile in
   hive-carto.cartography.reconcile.

   Model
   -----
   The datalog stale-edge SELECT (last-verified < cutoff, optional from
   restriction) is validated against the live :carto datalevin slot; these
   tests pin the PLUMBING around it via injected bridges:

     sweep! = (query q inputs) -> eids -> chunked :db/retractEntity transact

   Invariants under test:
   - retracted count == #eids the query returned, across chunk boundaries.
   - empty query result          => transact never called, retracted 0.
   - sweep-files! empty from-ids  => query never called (pure no-op).
   - nil bridges                  => {:reason :kg-bridge-unavailable}.
   - every transacted op is `[:db/retractEntity eid]` (never an assertion).
   - per-chunk transact failure is isolated: only successful chunks count.
   - sweep-files! threads from-ids into the query inputs (scoped sweep)."
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [clojure.test.check.clojure-test :as tc]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-carto.cartography.reconcile :as reconcile]
            [hive-carto.cartography.scan.tier :as tier]))

(def ^:private cutoff #inst "2026-05-22T00:00:00.000-00:00")

;; =============================================================================
;; Scenario adapter (trifecta subject)
;;
;; :found-eids   — eids the (stubbed) datalog SELECT returns as stale
;; :fail-chunks  — set of zero-based chunk indices whose transact throws
;; :mode         — :full | :files
;; :from-ids     — caller form-ids (only meaningful for :files)
;; =============================================================================

(defn run-scenario
  [{:keys [found-eids fail-chunks mode from-ids scope]
    :or   {found-eids [] fail-chunks #{} mode :full scope "test-scope"}}]
  (let [tx-calls    (atom [])
        query-calls (atom [])
        bridges {:query    (fn [_q inputs]
                             (swap! query-calls conj inputs)
                             (mapv vector found-eids))
                 :transact (fn [tx]
                             (let [idx (count @tx-calls)]
                               (swap! tx-calls conj tx)
                               (if (contains? fail-chunks idx)
                                 (throw (ex-info "transact boom" {:chunk idx}))
                                 {:ok true})))}
        result  (if (= mode :files)
                  (reconcile/sweep-files! scope (or from-ids []) cutoff bridges)
                  (reconcile/sweep-full-scope! scope cutoff bridges))]
    {:retracted       (:retracted result)
     :reason          (:reason result)
     :query-count     (count @query-calls)
     :query-inputs    @query-calls
     :tx-call-count   (count @tx-calls)
     :all-retract-ops? (every? (fn [tx] (every? #(= :db/retractEntity (first %)) tx))
                               @tx-calls)}))

(defn- eids [n] (mapv #(str "e" %) (range n)))

;; =============================================================================
;; Regression: individual invariants
;; =============================================================================

(deftest full-scope-retracts-all-found
  (testing "every eid the query returns is retracted via :db/retractEntity"
    (let [out (run-scenario {:found-eids (eids 5)})]
      (is (= 5 (:retracted out)))
      (is (= 1 (:tx-call-count out)) "5 eids fit in one chunk")
      (is (:all-retract-ops? out) "only retraction ops are transacted"))))

(deftest empty-result-skips-transact
  (testing "nothing stale => transact never called, retracted 0"
    (let [out (run-scenario {:found-eids []})]
      (is (= 0 (:retracted out)))
      (is (= 1 (:query-count out)) "query still runs")
      (is (= 0 (:tx-call-count out)) "but no transact"))))

(deftest files-empty-from-ids-is-pure-noop
  (testing "sweep-files! with no from-ids never even queries"
    (let [out (run-scenario {:mode :files :from-ids [] :found-eids (eids 9)})]
      (is (= 0 (:retracted out)))
      (is (= 0 (:query-count out)) "no query")
      (is (= 0 (:tx-call-count out)) "no transact"))))

(deftest files-threads-from-ids-into-query
  (testing "sweep-files! passes from-ids as the [?from ...] input"
    (let [out (run-scenario {:mode :files :from-ids ["fa" "fb" "fb"] :found-eids (eids 2)})
          inputs (first (:query-inputs out))]
      (is (= 2 (:retracted out)))
      ;; inputs = [scope cutoff from-ids tiers]; from-ids deduped
      (is (= #{"fa" "fb"} (set (nth inputs 2))) "from-ids threaded + deduped"))))

(deftest sweeps-default-to-the-clojure-tier
  (testing "both timestamp sweeps bind their own tier set, never the whole slot"
    (let [full  (first (:query-inputs (run-scenario {:found-eids (eids 1)})))
          files (first (:query-inputs (run-scenario {:mode :files
                                                     :from-ids ["fa"]
                                                     :found-eids (eids 1)})))]
      (is (= tier/clojure-tier (set (nth full 2))))
      (is (= tier/clojure-tier (set (nth files 3))))
      (testing "and that set excludes every tier a Clojure scan cannot re-stamp"
        (is (not (contains? tier/clojure-tier :runtime)))
        (is (not (contains? tier/clojure-tier (tier/provider-source-type :cbm))))))))

(deftest nil-bridges-reports-unavailable
  (testing "no KG bridge => explicit :kg-bridge-unavailable, no throw"
    (is (= :kg-bridge-unavailable
           (:reason (reconcile/sweep-full-scope! "s" cutoff nil))))
    (is (= :kg-bridge-unavailable
           (:reason (reconcile/sweep-files! "s" ["f"] cutoff nil))))))

(deftest superseded-aggregate-migration-is-scoped-and-noops-empty
  (let [queries (atom [])
        txs     (atom [])
        bridges {:query    (fn [_q inputs]
                             (swap! queries conj inputs)
                             [[101] [102]])
                 :transact (fn [tx] (swap! txs conj tx) {:ok true})}
        out     (reconcile/retract-superseded-aggregate-edges!
                 "scope-a" ["legacy-a" "legacy-a" "legacy-b"] bridges)]
    (testing "only Carto rows matched by scope + legacy identity are retracted"
      (is (= 2 (:requested out)))
      (is (= 2 (:matched out)))
      (is (= 2 (:retracted out)))
      (is (= [["scope-a" ["legacy-a" "legacy-b"]]] @queries))
      (is (= [[:db/retractEntity 101] [:db/retractEntity 102]] (first @txs))))
    (testing "no candidates means no query and no destructive transaction"
      (reset! queries [])
      (reset! txs [])
      (is (= {:retracted 0 :requested 0 :scope "scope-a"}
             (reconcile/retract-superseded-aggregate-edges! "scope-a" [] bridges)))
      (is (empty? @queries))
      (is (empty? @txs)))))

(deftest superseded-located-aggregate-migration-is-scoped-and-column-guarded
  (let [queries  (atom [])
        txs      (atom [])
        selector {:to "target-id" :relation :depends-on :source-type :automated
                  :file "/fixture/caller.clj" :line 12}
        bridges  {:query    (fn [_q inputs]
                              (swap! queries conj inputs)
                              [[201]])
                  :transact (fn [tx] (swap! txs conj tx) {:ok true})}
        out      (reconcile/retract-superseded-located-aggregate-edges!
                  "scope-a" [selector selector] bridges)]
    (testing "only the source-located, no-column query result is retracted"
      (is (= {:retracted 1 :requested 1 :matched 1 :scope "scope-a"} out))
      (is (= [["scope-a" [["target-id" :depends-on :automated
                              "/fixture/caller.clj" 12]]]]
             @queries))
      (is (= [[:db/retractEntity 201]] (first @txs))))
    (testing "no selector means no query and no destructive transaction"
      (reset! queries [])
      (reset! txs [])
      (is (= {:retracted 0 :requested 0 :scope "scope-a"}
             (reconcile/retract-superseded-located-aggregate-edges!
              "scope-a" [] bridges)))
      (is (empty? @queries))
      (is (empty? @txs)))))

(deftest chunking-spans-multiple-transacts
  (testing "> chunk-size eids split across multiple transacts, all counted"
    (let [out (run-scenario {:found-eids (eids 2500)})]
      (is (= 2500 (:retracted out)))
      (is (= 3 (:tx-call-count out)) "2500 / 1000 => 3 chunks"))))

(deftest per-chunk-failure-isolated
  (testing "a failing chunk is skipped; surviving chunks still retract"
    (let [out (run-scenario {:found-eids (eids 2500) :fail-chunks #{1}})]
      ;; chunks of 1000,1000,500; middle chunk fails => 1000+500 retracted
      (is (= 1500 (:retracted out)))
      (is (= 3 (:tx-call-count out)) "all chunks attempted"))))

;; =============================================================================
;; Trifecta subject (stable projection)
;; =============================================================================

(defn subject
  "Stable projection over run-scenario output for golden + mutation."
  [scenario]
  (select-keys (run-scenario scenario)
               [:retracted :reason :query-count :tx-call-count :all-retract-ops?]))

;; =============================================================================
;; Property: retracted == #found when no chunk fails, regardless of size
;; =============================================================================

(def ^:private gen-scenario
  (gen/let [n    (gen/choose 0 3500)
            mode (gen/elements [:full :files])
            _ff   (gen/elements [#{} #{0}])]
    {:found-eids (eids n)
     :mode       mode
     :from-ids   (when (= mode :files) ["fa" "fb"])
     :fail-chunks #{}}))

(tc/defspec prop-retracted-equals-found-when-no-failure 60
  (prop/for-all
    [scenario gen-scenario]
    (let [out (run-scenario scenario)
          ;; :files with empty from-ids no-ops; our gen always supplies from-ids
          expected (count (:found-eids scenario))]
      (= expected (:retracted out)))))

(tc/defspec prop-only-retraction-ops 60
  (prop/for-all
    [scenario gen-scenario]
    (:all-retract-ops? (run-scenario scenario))))

;; =============================================================================
;; Trifecta: golden + mutation
;; =============================================================================

(def ^:private cases
  {:full-5      {:found-eids (eids 5)}
   :full-empty  {:found-eids []}
   :full-2500   {:found-eids (eids 2500)}
   :files-noop  {:mode :files :from-ids [] :found-eids (eids 9)}
   :files-2     {:mode :files :from-ids ["fa" "fb"] :found-eids (eids 2)}
   :chunk-fail  {:found-eids (eids 2500) :fail-chunks #{1}}})

(deftrifecta reconcile-sweep-contract
  hive-carto.cartography.reconcile-trifecta-test/subject
  {:golden-path "test/golden/cartography/reconcile-sweep.edn"
   :cases       cases
   :gen           gen-scenario
   :pred          #(and (map? %) (integer? (:retracted %)) (>= (:retracted %) 0))
   :property-type :pred
   :num-tests     60
   :mutations     [["never-retracts" (constantly {:retracted 0})]
                   ["ignores-count"  (fn [_] {:retracted -1})]]})
