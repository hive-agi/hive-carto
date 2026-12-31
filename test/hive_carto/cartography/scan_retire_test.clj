;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan-retire-test
  "CARTO-WT-RETIRE-ON-SCAN: a direct or
   forced `carto scan` of a main checkout runs the same dead-worktree
   retirement a sync runs (`handlers.sync/retire-report!`), and a worktree's
   delta scan records its main checkout when it STARTS, so a scan that never
   finishes still leaves the proof the retirement reads.

   Every witness runs on the `universe-fixture` (a main checkout, a live
   worktree, the remains of a removed one). The scan pipeline itself is
   stubbed: what is under test is what the scan entry point owes BEFORE and
   AROUND it."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-carto.cartography.handlers.core :as core]
            [hive-carto.cartography.handlers.scan-run :as scan-run]
            [hive-carto.cartography.handlers.scan-state :as sstate]
            [hive-carto.cartography.handlers.sync :as sync]
            [hive-carto.cartography.scan :as scan]
            [hive-carto.cartography.test-support.universe-fixture :as fx]
            [hive-carto.cartography.worktree :as wt]
            [hive-carto.cartography.worktree.retired :as retired]))

(use-fixtures :each fx/with-universe-fixture)

(defn- forget-gone-finished-delta!
  "Overwrite what the fixture's FINISHED delta scans of the removed worktree
   left with rows that record no worktree, so the only proof left is whatever
   the test records itself. The atom row is laid over the persisted mirror
   (`sync/remembered-scan-states`), so overwriting it is enough."
  []
  (let [{:keys [gone gone-scope]} fx/*fx*
        plain {:status :done :result {:snippets 0}}]
    (swap! sstate/scan-state assoc gone plain gone-scope plain)))

(deftest a-direct-scan-of-a-main-checkout-reports-its-removed-worktree
  (let [{:keys [root gone-scope]} fx/*fx*]
    (doseq [[label gate] [["direct (fresh, gate skips)" {:skip? true :reason :up-to-date :stored-count 3}]
                          ["forced" {:skip? false :reason :forced}]]]
      (testing label
        (let [scanned (atom 0)
              state   (with-redefs [core/delta-gate    (fn [_ _] gate)
                                    scan/scan-project! (fn [_] (swap! scanned inc)
                                                         {:files 1 :snippets 1 :edges 0 :errors []})]
                        (core/run-scope! root {:force? (= :forced (:reason gate))}))]
          (is (= [gone-scope] (get-in state [:result :universe :retire-candidates]))
              "the scan reports the removed worktree scope, as a sync would")
          (is (contains? @sstate/scan-state gone-scope)
              "and, like a sync, purges nothing: only worktree-reap acts")
          (is (= (if (:skip? gate) 0 1) @scanned)))))))

(deftest a-scan-reports-what-a-sync-reports
  (let [{:keys [root]} fx/*fx*
        from-sync (-> (sync/sync-scope!* fx/sync-deps {:scope root})
                      :universe
                      (select-keys [:retire-candidates :retire-deferred :retire-renamed]))
        state     (with-redefs [core/delta-gate (fn [_ _] {:skip? true :stored-count 1})]
                    (core/run-scope! root))]
    (is (= from-sync
           (select-keys (get-in state [:result :universe])
                        [:retire-candidates :retire-deferred :retire-renamed])))))

(deftest a-scan-of-a-worktree-records-its-main-checkout-when-it-starts
  (let [{:keys [root pid live]} fx/*fx*]
    (swap! sstate/scan-state dissoc live)
    (with-redefs [core/delta-gate    (fn [_ _] {:skip? false :reason :forced})
                  scan/scan-project! (fn [_] (throw (ex-info "killed mid-scan" {})))]
      (core/run-scope! live {:force? true}))
    (let [row (get @sstate/scan-state live)]
      (is (= :error (:status row)) "the scan never finished")
      (is (= {:parent-id    pid
              :scope-id     (wt/scope-id pid "feat/live")
              :branch       "feat/live"
              :main-dir     root
              :worktree-dir live}
             (retired/scan-state-worktree row))
          "yet the row still records which main checkout the worktree belongs to"))))

(deftest a-started-but-unfinished-delta-scan-leaves-proof-for-retirement
  (let [{:keys [root pid gone gone-scope]} fx/*fx*
        _      (forget-gone-finished-delta!)
        w      {:parent-id pid :scope-id gone-scope :branch "feat/gone"
                :main-dir root :worktree-dir gone}
        before (sync/retire-report! pid root)]
    (is (not-any? #{gone-scope} (:retire-candidates before))
        "with no scan of it ever recorded, nothing proves the scope was this checkout's")
    ;; the scan started (seeded :running), recorded its worktree, then died
    (swap! sstate/scan-state assoc gone {:status :running :started-at 1})
    (scan-run/record-worktree!* {:resolve-scope      (constantly {:worktree w})
                                 :persist-and-stamp! (fn [& _] nil)}
                                gone)
    (is (= :running (:status (get @sstate/scan-state gone))))
    (is (= [gone-scope] (:retire-candidates (sync/retire-report! pid root)))
        "the start-recorded proof is enough for the retirement to name it")))

(deftest the-proof-rule-still-holds-for-a-start-recorded-worktree
  (let [{:keys [root pid live live-scope]} fx/*fx*]
    (testing "a live worktree recorded at start is never a candidate"
      (swap! sstate/scan-state assoc live {:status :running :started-at 1})
      (scan-run/record-worktree!* {:resolve-scope      (constantly
                                                        {:worktree {:parent-id pid :scope-id live-scope
                                                                    :branch "feat/live" :main-dir root
                                                                    :worktree-dir live}})
                                   :persist-and-stamp! (fn [& _] nil)}
                                  live)
      (is (not-any? #{live-scope} (:retire-candidates (sync/retire-report! pid root)))))
    (testing "a dead worktree recorded for ANOTHER main dir is not this checkout's"
      (forget-gone-finished-delta!)
      (let [other (.getPath (io/file root "elsewhere"))
            dead  (.getPath (io/file other ".claude" "worktrees" "x"))
            scope (wt/scope-id pid "feat/x")]
        (swap! sstate/scan-state assoc dead
               {:status :running :worktree {:parent-id pid :scope-id scope :branch "feat/x"
                                            :main-dir other :worktree-dir dead}})
        (try
          (is (not-any? #{scope} (:retire-candidates (sync/retire-report! pid root))))
          (finally (swap! sstate/scan-state dissoc dead)))))))

(deftest a-plain-scope-records-no-worktree
  (let [{:keys [root]} fx/*fx*
        persisted (atom 0)]
    (is (nil? (scan-run/record-worktree!* {:resolve-scope      (constantly {:project-id "p" :project-dir root})
                                           :persist-and-stamp! (fn [& _] (swap! persisted inc))}
                                          "p")))
    (is (zero? @persisted))
    (is (not (contains? (get @sstate/scan-state "p") :worktree)))))

(deftest a-failing-retire-report-never-fails-the-scan
  (let [finalized (atom nil)
        state     (scan-run/run-scope!*
                   {:scan-running?   (constantly true)
                    :seed-running!   (fn [_])
                    :finalize-scope! (fn [_ s] (reset! finalized s) s)
                    :delta-gate      (fn [_ _] {:skip? true :stored-count 1})
                    :retire-report!  (fn [_] (throw (ex-info "registry down" {})))}
                   "retire-fails" nil)]
    (is (contains? state :result) "the scan finalizes with its result")
    (is (= :retire-report-failed (get-in @finalized [:result :universe :error])))))
