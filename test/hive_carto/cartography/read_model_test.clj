;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.read-model-test
  "Card [CARTO-SCALE-T3] 20260914120914-7b53e888: whole-scope client-filtered
   reads are served from a per-scope catalog, and the catalog never answers
   after a write to its scope."
  (:require [clojure.test :refer [deftest testing is use-fixtures]]
            [hive-carto.cartography.read-model :as rm]))

(use-fixtures :each (fn [t]
                      (rm/clear!)
                      (try (binding [rm/*stale-wait-ms* 60000] (t))
                           (finally (rm/clear!)))))

(defn- counting-loader
  [rows]
  (let [calls (atom 0)]
    [(fn [] (swap! calls inc) rows) calls]))

(def ^:private rows
  [{:id "1" :tags ["carto" "qn:a/x" "form:defn"]}
   {:id "2" :tags ["carto" "qn:a/y" "form:def"]}])

(deftest one-scroll-serves-repeated-reads
  (let [[loader calls] (counting-loader rows)]
    (is (= {:entries rows :truncated? false :cached? false}
           (rm/entries ["s"] 200000 loader)))
    (is (:cached? (rm/entries ["s"] 200000 loader)))
    (is (:cached? (rm/entries ["s"] 200000 loader)))
    (is (= 1 @calls))))

(deftest a-write-to-the-scope-invalidates-its-catalog
  (let [[loader calls] (counting-loader rows)]
    (rm/entries ["s"] 200000 loader)
    (rm/note-write! "s")
    (is (not (:cached? (rm/entries ["s"] 200000 loader))))
    (is (= 2 @calls))))

(deftest a-write-to-another-scope-does-not
  (let [[loader calls] (counting-loader rows)]
    (rm/entries ["s"] 200000 loader)
    (rm/note-write! "other")
    (is (:cached? (rm/entries ["s"] 200000 loader)))
    (is (= 1 @calls))))

(deftest a-write-that-cannot-name-its-scope-invalidates-every-catalog
  (let [[loader calls] (counting-loader rows)]
    (rm/entries ["s"] 200000 loader)
    (rm/entries ["t"] 200000 loader)
    (rm/note-write! nil)
    (is (not (:cached? (rm/entries ["s"] 200000 loader))))
    (is (not (:cached? (rm/entries ["t"] 200000 loader))))
    (is (= 4 @calls))))

(deftest a-write-landing-during-the-scroll-is-never-missed
  (testing "generations are captured BEFORE the loader runs"
    (let [calls  (atom 0)
          loader (fn []
                   (when (= 1 (swap! calls inc))
                     (rm/note-write! "s"))
                   rows)]
      (rm/entries ["s"] 200000 loader)
      (is (not (:cached? (rm/entries ["s"] 200000 loader)))
          "the catalog built across a write is invalid on its next read"))))

(deftest a-store-that-did-not-answer-is-not-cached
  (let [calls  (atom 0)
        loader (fn [] (swap! calls inc) nil)]
    (is (= [] (:entries (rm/entries ["s"] 200000 loader))))
    (rm/entries ["s"] 200000 loader)
    (is (= 2 @calls))))

(deftest the-ttl-bounds-a-catalog
  (let [[loader calls] (counting-loader rows)]
    (rm/entries ["s"] 200000 loader)
    (with-redefs [rm/ttl-ms 0]
      (is (not (:cached? (rm/entries ["s"] 200000 loader)))))
    (is (= 2 @calls))))

(deftest least-recently-used-scopes-are-evicted
  (let [[loader _] (counting-loader rows)]
    (with-redefs [rm/max-buckets 2]
      (rm/entries ["a"] 10 loader)
      (Thread/sleep 2)
      (rm/entries ["b"] 10 loader)
      (Thread/sleep 2)
      (rm/entries ["a"] 10 loader)
      (Thread/sleep 2)
      (rm/entries ["c"] 10 loader)
      (is (= #{["a"] ["c"]} (set (keys (rm/snapshot))))))))

(deftest a-full-scroll-is-marked-truncated
  (let [[loader _] (counting-loader rows)]
    (is (:truncated? (rm/entries ["s"] 2 loader)))
    (is (not (:truncated? (rm/entries ["u"] 3 loader))))))

(deftest every-facade-write-invalidates-the-catalog-it-touches
  (require 'hive-carto.cartography.vectordb-facade 'hive-spi.memory.ports)
  (let [[loader calls] (counting-loader rows)
        add!  (resolve 'hive-carto.cartography.vectordb-facade/index-memory-entry!)
        del!  (resolve 'hive-carto.cartography.vectordb-facade/delete-entry!)]
    (with-redefs-fn {(resolve 'hive-carto.cartography.vectordb.base/carto-store) (constantly ::store)
                     (resolve 'hive-spi.memory.ports/add-entry!)    (fn [_ e] (:id e))
                     (resolve 'hive-spi.memory.ports/delete-entry!) (fn [_ _] {:success? true})}
      (fn []
        (rm/entries ["s"] 10 loader)
        (add! {:id "x" :project-id "s"})
        (is (not (:cached? (rm/entries ["s"] 10 loader))) "an add to the scope")
        (del! "x")
        (is (not (:cached? (rm/entries ["s"] 10 loader))) "a delete by id")
        (is (= 3 @calls))))))

(deftest matching-is-the-conjunctive-tag-filter
  (is (= [(first rows)] (rm/matching rows ["carto" "form:defn"])))
  (is (= rows (rm/matching rows ["carto"])))
  (is (= rows (rm/matching rows [])))
  (is (= [] (rm/matching rows ["form:ns"]))))

;; Card [CARTO-READ-LATENCY] 20261120195421-428c37a7: a read never blocks on
;; rebuilding a catalog it already holds.

(def ^:private fresh-rows
  [{:id "3" :tags ["carto" "qn:a/z" "form:defn"]}])

(defn- gated-loader
  "A loader answering `rows` once `gate` is delivered. -> [loader calls]"
  [gate rows]
  (let [calls (atom 0)]
    [(fn [] (swap! calls inc) @gate rows) calls]))

(defn- await-cached
  "Poll `entries` of [\"s\"] until it answers a valid catalog, at most ~2 s."
  [loader]
  (loop [n 0]
    (let [a (rm/entries ["s"] 200000 loader)]
      (if (or (and (:cached? a) (not (:stale? a))) (> n 200))
        a
        (do (Thread/sleep 10) (recur (inc n)))))))

(deftest an-invalidated-catalog-answers-stale-while-it-is-rebuilt
  (rm/entries ["s"] 200000 (constantly rows))
  (rm/note-write! "s")
  (let [gate            (promise)
        [loader calls]  (gated-loader gate fresh-rows)
        t0              (System/nanoTime)
        answer          (binding [rm/*stale-wait-ms* 20]
                          (rm/entries ["s"] 200000 loader))
        ms              (/ (- (System/nanoTime) t0) 1e6)]
    (testing "the previous catalog answers, marked, without waiting on the rebuild"
      (is (= rows (:entries answer)))
      (is (true? (:stale? answer)))
      (is (nat-int? (:age-ms answer)))
      (is (< ms 1000)))
    (testing "concurrent readers share the one rebuild"
      (binding [rm/*stale-wait-ms* 0]
        (is (:stale? (rm/entries ["s"] 200000 loader))))
      (deliver gate true)
      (is (= fresh-rows (:entries (await-cached loader))))
      (is (= 1 @calls)))))

(deftest a-rebuild-that-finds-a-valid-catalog-does-not-scroll-again
  (rm/entries ["s"] 200000 (constantly rows))
  (let [calls   (atom 0)
        loader  (fn [] (swap! calls inc) fresh-rows)
        answer  ((#'rm/rebuild [["s"] nil] ["s"] 200000 loader))]
    (is (= rows (:entries answer)))
    (is (true? (:cached? answer)))
    (is (zero? @calls)))
  (rm/note-write! "s")
  (let [calls   (atom 0)
        loader  (fn [] (swap! calls inc) fresh-rows)
        answer  ((#'rm/rebuild [["s"] nil] ["s"] 200000 loader))]
    (is (= fresh-rows (:entries answer)) "an invalid catalog is still rebuilt")
    (is (= 1 @calls))))

(deftest a-rebuild-that-lands-in-time-answers-fresh
  (rm/entries ["s"] 200000 (constantly rows))
  (rm/note-write! "s")
  (let [answer (rm/entries ["s"] 200000 (constantly fresh-rows))]
    (is (= fresh-rows (:entries answer)))
    (is (not (contains? answer :stale?)))
    (is (false? (:cached? answer)))))

(deftest a-failed-rebuild-keeps-the-previous-catalog
  (rm/entries ["s"] 200000 (constantly rows))
  (rm/note-write! "s")
  (testing "a store that does not answer"
    (let [answer (rm/entries ["s"] 200000 (constantly nil))]
      (is (= rows (:entries answer)))
      (is (:stale? answer))
      (is (= :store-unanswered (:refresh-error answer)))))
  (testing "a loader that throws"
    (let [answer (rm/entries ["s"] 200000 #(throw (ex-info "boom" {})))]
      (is (= rows (:entries answer)))
      (is (= "boom" (:refresh-error answer))))))

(deftest a-catalog-past-the-stale-horizon-is-reloaded-synchronously
  (rm/entries ["s"] 200000 (constantly rows))
  (rm/note-write! "s")
  (binding [rm/*stale-max-ms* 0
            rm/*stale-wait-ms* 0]
    (let [answer (rm/entries ["s"] 200000 (constantly fresh-rows))]
      (is (= fresh-rows (:entries answer)))
      (is (not (contains? answer :stale?))))))
