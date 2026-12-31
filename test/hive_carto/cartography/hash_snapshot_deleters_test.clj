;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.hash-snapshot-deleters-test
  "CARTO-HASH-SNAPSHOT-DELETERS: every path
   that deletes hash rows without going through `scan/store-hashes!` brings
   the stored-hash snapshot (`staleness.stat-cache`) up to date itself, so the
   next `stored-hashes` answers without the deleted files at once, not after
   `stored-ttl-ms`.

   Runs on `test-support.universe-fixture`: the stores are the host ports a
   real JVM uses, so `purge-scope!`, `retract-files!` and `delete-file!` run
   unmodified. No with-redefs."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-carto.cartography.delete-file :as delete-file]
            [hive-carto.cartography.purge :as purge]
            [hive-carto.cartography.query :as query]
            [hive-carto.cartography.scan.universe :as universe]
            [hive-carto.cartography.staleness.stat-cache :as sc]
            [hive-carto.cartography.test-support.universe-fixture :as fx]))

(use-fixtures :each
  (fn [f]
    (sc/invalidate-stored!)
    (try (fx/with-universe-fixture f)
         (finally (sc/invalidate-stored!)))))

(defn- counting-loader
  "`query/get-stored-hashes` that counts its store reads into `n`."
  [n]
  (fn [opts] (swap! n inc) (query/get-stored-hashes opts)))

(deftest purge-drops-the-scope-snapshot-at-once
  (let [{:keys [pid own removed]} fx/*fx*
        n      (atom 0)
        loader (counting-loader n)
        opts   {:scope pid}]
    (testing "the snapshot holds the scope's hash rows before the purge"
      (is (contains? (sc/stored-hashes loader opts) own))
      (is (contains? (sc/stored-hashes loader opts) removed))
      (is (= 1 @n) "the second read is served from the snapshot"))
    (purge/purge-scope! pid :i-mean-it true)
    (is (= {} (sc/stored-hashes loader opts))
        "the next read answers the empty map, no TTL wait")
    (is (= 2 @n) "the purge dropped the snapshot, so the store was read again")))

(deftest retract-files-patches-the-removed-files-out
  (let [{:keys [pid own app removed]} fx/*fx*
        n      (atom 0)
        loader (counting-loader n)
        opts   {:scope pid}]
    (is (contains? (sc/stored-hashes loader opts) removed))
    (let [res (universe/retract-files! pid [removed]
                                       {:sweep-fn (fn [_ _] {:retracted 0 :retracted-ids []})
                                        :edges-fn (fn [_ _] {:retracted 0})})]
      (is (= 1 (:hash-rows res))))
    (let [after (sc/stored-hashes loader opts)]
      (is (not (contains? after removed)) "the retracted file is gone at once")
      (is (contains? after own) "every other file keeps its sha")
      (is (contains? after app)))
    (is (= 1 @n) "patched in place: the store was not read again")
    (is (= (query/get-stored-hashes opts) (sc/stored-hashes loader opts))
        "the patched snapshot equals what the store now holds")))

(deftest delete-file-patches-its-hash-row-out
  (let [{:keys [pid own removed]} fx/*fx*
        n      (atom 0)
        loader (counting-loader n)
        opts   {:scope pid}]
    (is (contains? (sc/stored-hashes loader opts) removed))
    (let [res (delete-file/delete-file!
               {:file removed :scope pid :i-mean-it true :keep-on-disk true}
               {:git-repo?     (constantly false)
                :git-tracked?  (constantly false)
                :retract-edges (fn [_] {:retracted 0})})]
      (is (false? (:dry-run? res)))
      (is (pos? (get-in res [:store :deleted] 0))))
    (let [after (sc/stored-hashes loader opts)]
      (is (not (contains? after removed)))
      (is (contains? after own)))
    (is (= (query/get-stored-hashes opts) (sc/stored-hashes loader opts)))))

(deftest note-deleted-falls-back-to-a-drop-when-it-cannot-name-the-effect
  (let [n      (atom 0)
        loader (fn [_] (swap! n inc) {"/a.clj" "a" "/b.clj" "b"})
        opts   {:scope "s"}
        row    {:id "h-a" :tags ["carto" "hash" "file:/a.clj" "sha:a"]}]
    (sc/stored-hashes loader opts)
    (testing "a clean delete is patched in place"
      (sc/note-deleted! "s" [row] {:deleted-ids ["h-a"] :failed []})
      (is (= {"/b.clj" "b"} (sc/stored-hashes loader opts)))
      (is (= 1 @n)))
    (testing "a delete with failures drops the snapshot"
      (sc/note-deleted! "s" [row] {:deleted-ids [] :failed [{:id "x"}]})
      (sc/stored-hashes loader opts)
      (is (= 2 @n)))
    (testing "no summary drops the snapshot"
      (sc/note-deleted! "s" [row] nil)
      (sc/stored-hashes loader opts)
      (is (= 3 @n)))))

(deftest hash-removals-groups-deleted-hash-rows-by-tier
  (is (= {"hash" #{"/a.clj"} "hash-polyglot" #{"/x.go"}}
         (sc/hash-removals [{:id 1 :tags ["carto" "hash" "file:/a.clj"]}
                            {:id 2 :tags ["carto" "hash-polyglot" "file:/x.go"]}
                            {:id 3 :tags ["carto" "qn:a/b" "file:/a.clj"]}
                            {:id 4 :tags ["carto" "hash" "file:/kept.clj"]}]
                           [1 2 3]))))
