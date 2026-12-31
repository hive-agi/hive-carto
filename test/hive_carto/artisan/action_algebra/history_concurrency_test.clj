;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.history-concurrency-test
  "Card [CARTO-SCALE-T4c]: concurrent commits chain; they never fork the
   ActionLog with a commit left unreachable from HEAD."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-carto.artisan.action-algebra.commit :as commit]
            [hive-carto.artisan.action-algebra.store :as store])
  (:import [java.util.concurrent CountDownLatch]))

(use-fixtures :each
  (fn [t]
    (store/reset-for-test!)
    (store/set-db-path! (store/make-mem-config (str (java.util.UUID/randomUUID))))
    (store/ensure-conn!)
    (try (t) (finally (store/reset-for-test!)))))

(defn- chain
  "Commit ids reachable from HEAD by parent links, newest first."
  []
  (loop [c (store/head-commit) acc []]
    (if c
      (recur (some-> (:commit/parent-id c) store/load-commit) (conj acc (:commit/id c)))
      acc)))

(deftest concurrent-commits-form-one-chain
  (let [n       12
        start   (CountDownLatch. 1)
        workers (doall
                 (for [i (range n)]
                   (future
                     (.await start)
                     (commit/record-snapshot-action!
                      {:action/verb :test :i i} {} [] {}))))]
    (.countDown start)
    (let [results (mapv deref workers)
          ids     (set (keep #(get-in % [:ok :commit-id]) results))]
      (is (= n (count ids)) "every commit landed")
      (testing "every landed commit is reachable from HEAD, in one line"
        (is (= ids (set (chain))))
        (is (= n (count (chain))))))))

(deftest advance-head-refuses-a-stale-expected-head
  (commit/record-snapshot-action! {:action/verb :test} {} [] {})
  (let [head (:commit/id (store/head-commit))]
    (is (thrown? Exception (store/advance-head! "not-the-head" "x")))
    (is (= head (:commit/id (store/head-commit))) "HEAD did not move")
    (store/advance-head! head nil)
    (is (nil? (store/head-commit)))))
