;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.settled-outcome-test
  "Card [CWF-3] 20261217155746-299de49d: a post-write pass ends with ONE
   action-log transact (settled outcome + owed-marker clear), proven with a
   recording stub journal bound through `*journal*` (no with-redefs), and the
   same rows land in a real in-memory store as the former two writes left."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.artisan.action-algebra.store :as store]
            [hive-carto.carto-editing.settled-outcome :as so]))

(defn- recording-journal
  "A journal port over an in-memory set of stored commit ids, recording every
   call in `calls`."
  [stored calls]
  {:query     (fn [_q id] (swap! calls conj [:query id]) (when (contains? stored id) 1))
   :transact! (fn [tx] (swap! calls conj [:transact tx]) {:tx-data tx})})

(deftest end-of-pass-tx-is-one-entity-value
  (is (= [{:commit/id "c1" :commit/index-outcome "{:reindex :indexed}" :commit/reproject-scope ""}]
         (so/end-of-pass-tx "c1" true true {:reindex :indexed})))
  (is (= [{:commit/id "c1" :commit/index-outcome "{:reindex :error}"}]
         (so/end-of-pass-tx "c1" true false {:reindex :error})))
  (is (= [] (so/end-of-pass-tx "ghost" false true {:reindex :indexed}))
      "an unstored commit mints no ghost"))

(deftest settle-is-one-query-and-one-transact
  (let [calls (atom [])]
    (binding [so/*journal* (recording-journal #{"c1"} calls)]
      (is (= {:recorded? true :cleared? true} (so/settle! "c1" true {:reindex :indexed}))))
    (is (= [:query :transact] (mapv first @calls)) "one stored? read, ONE write")
    (is (= 1 (count (second (second @calls)))) "the write is one entity"))
  (testing "an unknown commit writes nothing"
    (let [calls (atom [])]
      (binding [so/*journal* (recording-journal #{} calls)]
        (is (= {:recorded? false :cleared? false} (so/settle! "nope" true {:reindex :indexed}))))
      (is (= [:query] (mapv first @calls)))))
  (testing "a failing write never throws (it is logged, naming the commit; the commit stays owed)"
    (binding [so/*journal* {:query (constantly 1) :transact! (fn [_] (throw (ex-info "down" {})))}]
      (is (= {:recorded? false :cleared? false} (so/settle! "c1" true {:reindex :indexed}))))))

(deftest settle-lands-what-the-two-writes-did
  (store/reset-for-test!)
  (store/set-db-path! (store/make-mem-config (str (random-uuid))))
  (try
    (store/transact! [{:commit/id "c1" :commit/reproject-scope "/scope"}])
    (so/settle! "c1" true {:reindex :indexed})
    (is (= {:reindex :indexed} (so/lookup "c1")))
    (is (= "" (store/query '[:find ?s . :where [?e :commit/id "c1"] [?e :commit/reproject-scope ?s]])))
    (is (empty? (store/commits-owing-reprojection)))
    (finally (store/reset-for-test!))))
