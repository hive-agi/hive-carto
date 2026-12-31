;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.vectordb-deadline-test
  "A :carto store that stops answering must fail the caller, not hold it.

   The stub blocks instead of answering, which is what a dead Qdrant did on
   2026-09-21 while its container still reported healthy. The deadline is read
   per call from a dynamic var, so the tests bind it to 200ms rather than
   waiting out the 15s default."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.vectordb-facade :as facade]
            [hive-carto.runtime.ports :as ports]
            [hive-spi.memory.ports :as memory]
            [hive-carto.cartography.vectordb-deadline :as deadline]
            [hive-carto.cartography.store-breaker :as breaker]))

(defn- blocking-store
  "A store whose every read parks until RELEASE is delivered. Each call counts
   itself in STARTED so a test can prove the call was really made."
  [release started]
  (let [park (fn [answer]
               (swap! started inc)
               (deref release 60000 :never-released)
               answer)]
    (reify
      memory/IMemoryStore
      (connect! [_ _] true)
      (disconnect! [_] true)
      (connected? [_] true)
      (health-check [_] {:ok true})
      (add-entry! [_ entry] (:id entry))
      (get-entry [_ _id] (park {:id "answered"}))
      (update-entry! [_ _id _updates] nil)
      (delete-entry! [_ _id] nil)
      (query-entries [_ _opts] (park []))
      (search-similar [_ _query _opts] (park []))
      (supports-semantic-search? [_] true)
      (cleanup-expired! [_] {:count 0 :deleted-ids []})
      (entries-expiring-soon [_ _days _opts] [])
      (find-duplicate [_ _type _hash _opts] (park nil))
      (store-status [_] {:status :ok})
      (reset-store! [_] nil))))

(defn- answering-store
  [answer]
  (reify
    memory/IMemoryStore
    (connect! [_ _] true)
    (disconnect! [_] true)
    (connected? [_] true)
    (health-check [_] {:ok true})
    (add-entry! [_ entry] (:id entry))
    (get-entry [_ _id] answer)
    (update-entry! [_ _id _updates] nil)
    (delete-entry! [_ _id] nil)
    (query-entries [_ _opts] [answer])
    (search-similar [_ _query _opts] [answer])
    (supports-semantic-search? [_] true)
    (cleanup-expired! [_] {:count 0 :deleted-ids []})
    (entries-expiring-soon [_ _days _opts] [])
    (find-duplicate [_ _type _hash _opts] answer)
    (store-status [_] {:status :ok})
    (reset-store! [_] nil)))

(defn- unresponsive
  "Run THUNK against a store that never answers, with a 200ms deadline, and
   return the ex-data of the failure it must throw.

   The call runs against a breaker slot table of its own, so the read is
   really sent and its miss neither refuses the next test's reads nor touches
   the process-wide :carto slot."
  [thunk]
  (let [release (promise)
        started (atom 0)]
    (try
      (ports/with-ports {:memory/store (fn [_slot] (blocking-store release started))}
        (binding [deadline/*read-deadline-ms* 200
                  deadline/*search-deadline-ms* 200
                  breaker/*slots* (atom {})]
          (let [ex (is (thrown? clojure.lang.ExceptionInfo (thunk)))]
            (assoc (ex-data ex) :started @started))))
      (finally
        (deliver release :done)))))

(clojure.test/use-fixtures :each
  (fn [run]
    ;; Every read here settles the :carto breaker. Give the tests a slot table
    ;; of their own so they never close or open the one live reads go through.
    (binding [breaker/*slots* (atom {})]
      (run))))

(deftest every-read-fails-when-the-store-stops-answering
  (testing "a store that never answers costs one deadline, not an unbounded wait"
    (doseq [[op thunk] [[:get-entry-by-id    #(facade/get-entry-by-id "snippet-1")]
                        [:get-entries-by-ids #(facade/get-entries-by-ids ["a" "b"])]
                        [:query-entries      #(facade/query-entries :limit 5)]
                        [:find-duplicate     #(facade/find-duplicate "snippet" "deadbeef")]
                        [:search-similar     #(facade/search-similar "resolve-scope")]]]
      (let [started (System/currentTimeMillis)
            data    (unresponsive thunk)
            elapsed (- (System/currentTimeMillis) started)]
        (is (= :carto/vector-store-unresponsive (:error data))
            (str op " must report the store, not a nil answer"))
        (is (= op (:op data)))
        (is (= :carto (:slot data)))
        (is (= 1 (:started data)) (str op " reached the store exactly once"))
        (is (< elapsed 10000)
            (str op " returned in " elapsed "ms, so the caller is bounded"))))))

(deftest a-miss-is-still-nil-when-the-store-answers
  (testing "the deadline does not turn a legitimate empty answer into a failure"
    (ports/with-ports {:memory/store (fn [_slot] (answering-store nil))}
      (is (nil? (facade/get-entry-by-id "absent")))
      (is (nil? (facade/find-duplicate "snippet" "no-such-hash")))))
  (testing "and an answer passes through unchanged"
    (ports/with-ports {:memory/store (fn [_slot] (answering-store {:id "x"}))}
      (is (= {:id "x"} (facade/get-entry-by-id "x")))
      (is (= [{:id "x"}] (facade/query-entries :limit 1)))
      (is (= [{:id "x"}] (facade/search-similar "x"))))))

(deftest an-empty-id-list-never-reaches-the-store
  (testing "get-entries-by-ids short-circuits before the deadline and the store"
    (let [release (promise)
          started (atom 0)]
      (try
        (ports/with-ports {:memory/store (fn [_slot] (blocking-store release started))}
          (is (= [] (facade/get-entries-by-ids [])))
          (is (= [] (facade/get-entries-by-ids [nil nil])))
          (is (zero? @started)))
        (finally (deliver release :done))))))

(deftest a-store-failure-propagates-unchanged
  (testing "the deadline wrapper does not swallow or relabel a real error"
    (ports/with-ports {:memory/store (fn [_slot]
                                       (throw (ex-info "boom" {:error :store/broken})))}
      (is (= :store/broken
             (:error (ex-data (is (thrown? clojure.lang.ExceptionInfo
                                           (facade/get-entry-by-id "x"))))))))))
