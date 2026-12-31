;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.outside-root-rows-test
  "Tracked rows whose path lies in ANOTHER checkout: staleness must not track them, a sync must
   retract them, and a forced sync path outside the root is never hashed
   under the scope."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.query :as query]
            [hive-carto.cartography.scan.discovery :as discovery]
            [hive-carto.cartography.scan.universe :as universe]))

(deftest outside-root-paths-judges-root-and-main-checkout
  (let [root "/w/hive/hive-hot"
        in   "/w/hive/hive-hot/src/hive_hot/core.clj"
        wt   "/w/hive-wt/dw1-hot-plan/src/hive_hot/core.clj"
        sib  "/w/hive/hive-hot-old/src/x.clj"]
    (testing "a main checkout keeps only paths under its root"
      (is (= [wt] (discovery/outside-root-paths root nil [in wt])))
      (is (= [sib] (discovery/outside-root-paths root nil [sib in]))
          "a sibling directory sharing the root as a string prefix is outside"))
    (testing "a worktree also owns the main checkout rows it inherits"
      (is (= [] (discovery/outside-root-paths "/w/hive-wt/dw1-hot-plan" root [in wt]))))
    (testing "degenerate input"
      (is (= [] (discovery/outside-root-paths nil nil [wt])))
      (is (= [wt] (discovery/outside-root-paths root nil [wt wt nil 3]))))))

(deftest reap-outside-root-files-retracts-only-outside-paths
  (let [calls (atom [])
        deps  {:retract-fn (fn [pid paths]
                             (swap! calls conj [pid paths])
                             {:retracted 2 :edges-retracted 1 :hash-rows (count paths)})}
        root  "/w/hive/hive-hot"
        wt    "/w/hive-wt/dw1-hot-plan/src/hive_hot/plan.cljc"]
    (testing "outside paths are retracted under the scope's key"
      (is (= {:outside-files 1 :retracted 2 :edges-retracted 1 :hash-rows 1}
             (universe/reap-outside-root-files!
              "hive-hot" root nil [(str root "/src/a.clj") wt] deps)))
      (is (= [["hive-hot" [wt]]] @calls)))
    (testing "a caller cannot widen the reap to owned files"
      (reset! calls [])
      (is (= 0 (:outside-files (universe/reap-outside-root-files!
                                "hive-hot" root nil [(str root "/src/a.clj")] deps))))
      (is (empty? @calls)))
    (testing "a throwing retract is reported, never thrown"
      (is (= 1 (:outside-files (universe/reap-outside-root-files!
                                "hive-hot" root nil [wt]
                                {:retract-fn (fn [_ _] (throw (ex-info "boom" {})))})))))))

(deftest query-stale-reports-and-untracks-outside-rows
  (let [dir   (doto (java.io.File/createTempFile "carto-outside" "")
                (.delete) (.mkdirs))
        root  (.getCanonicalPath dir)
        own   (str root "/src/a.clj")
        leak  "/nonexistent/hive-wt/other-checkout/src/a.clj"
        stale (query/query-stale
               {:scope            root
                :stored-hashes-fn (fn [_] {own "sha-a" leak "sha-b"})
                :hash-fn          (fn [p] (when (= p own) "sha-a"))
                :walk-fn          (fn [_ _] #{own})
                :worktree-fn      (constantly nil)})]
    (try
      (is (= [leak] (:outside-files stale)))
      (is (= 1 (:total-tracked stale)) "the leaked row is not tracked")
      (is (empty? (:stale-files stale))
          "the leaked row is not reported :deleted, which would reap by path")
      (finally (.delete dir)))))
