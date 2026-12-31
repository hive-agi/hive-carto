;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.scan-route-warm-test
  "The delta gate is authoritative for scan routing: warm-stale goes through
   the incremental flow, cold/forced through the full pipeline, warm-fresh
   skips. See kanban CARTO-SCAN-ROUTE-WARM."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.handlers.scan-run :as scan-run]
            [hive-carto.cartography.scan :as scan]))

(defn- run-with
  "Drive run-scope!* with a stubbed gate + spies. Returns {:route kw
   :finalized state} where :route names which pipeline actually ran."
  [gate-verdict {:keys [incremental?] :or {incremental? true}}]
  (let [route     (atom nil)
        finalized (atom nil)
        deps      {:scan-running?   (fn [_] true)
                   :seed-running!   (fn [_])
                   :finalize-scope! (fn [_pid state] (reset! finalized state) state)
                   :delta-gate      (fn [_pid _opts] gate-verdict)
                   :incremental!    (when incremental?
                                      (fn [_pid]
                                        (reset! route :incremental)
                                        {:route :incremental :synced-files 2}))}]
    (with-redefs [scan/scan-project! (fn [_]
                                       (reset! route :full)
                                       {:files 9 :snippets 9 :edges 9})]
      (scan-run/run-scope!* deps "route-test-scope" nil))
    {:route @route :finalized @finalized}))

(deftest warm-stale-routes-through-the-incremental-flow
  (let [{:keys [route finalized]} (run-with {:skip? false :reason :warm-stale} {})]
    (is (= :incremental route) "the full pipeline must not run")
    (is (= :incremental (get-in finalized [:result :routed]))
        "the result names the route taken so a rebuild-seeker knows to force")))

(deftest cold-and-forced-verdicts-run-the-full-pipeline
  (testing "cold"
    (is (= :full (:route (run-with {:skip? false :reason :cold} {})))))
  (testing "forced"
    (is (= :full (:route (run-with {:skip? false :reason :forced} {})))))
  (testing "coverage-changed"
    (is (= :full (:route (run-with {:skip? false :reason :coverage-changed} {}))))))

(deftest warm-fresh-still-skips-entirely
  (let [{:keys [route finalized]} (run-with {:skip? true :reason :up-to-date
                                             :stored-count 42} {})]
    (is (nil? route) "neither pipeline runs on a fresh scope")
    (is (true? (get-in finalized [:result :skipped])))))

(deftest an-absent-incremental-fn-preserves-the-pre-routing-behaviour
  (let [{:keys [route]} (run-with {:skip? false :reason :warm-stale}
                                  {:incremental? false})]
    (is (= :full route)
        "warm-stale without a wired incremental! must fall back to a full scan,
         never silently do nothing")))