;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.vectordb-breaker-test
  "A dead :carto store must cost ONE deadline per breaker window, not one per
   read, and a store that comes back must be read again.

   The store here counts every read that reaches it, so the tests assert on
   what was SENT, not on wall-clock alone. The read deadline is bound to
   150ms and the breaker's clock is a stepped atom, so a 60s window is
   crossed without waiting."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-carto.cartography.store-breaker :as breaker]
            [hive-carto.cartography.vectordb-deadline :as deadline]
            [hive-carto.cartography.vectordb-facade :as facade]
            [hive-carto.runtime.ports :as ports]
            [hive-spi.memory.ports :as memory]))

(use-fixtures :each
  (fn [run]
    ;; A slot table of its own: the facade hard-codes the :carto slot, and the
    ;; process table is the one live reads on other threads go through.
    (binding [breaker/*slots* (atom {})]
      (run))))

(defn- switchable-store
  "A store whose reads count themselves in SENT and then behave as MODE says:
   :dead parks until RELEASE is delivered, :throws raises, :healthy answers.
   Writes count themselves in WRITTEN and always succeed."
  [mode release sent written]
  (let [read (fn [answer]
               (swap! sent inc)
               (case @mode
                 :dead    (do (deref release 60000 :never-released) answer)
                 :throws  (throw (ex-info "boom" {:error :store/broken}))
                 :healthy answer))]
    (reify
      memory/IMemoryStore
      (connect! [_ _] true)
      (disconnect! [_] true)
      (connected? [_] true)
      (health-check [_] {:ok true})
      (add-entry! [_ entry] (:id entry))
      (get-entry [_ id] (read {:id id}))
      (update-entry! [_ _id _updates] nil)
      (delete-entry! [_ _id] (swap! written inc) true)
      (query-entries [_ _opts] (read []))
      (search-similar [_ _query _opts] (read []))
      (supports-semantic-search? [_] true)
      (cleanup-expired! [_] {:count 0 :deleted-ids []})
      (entries-expiring-soon [_ _days _opts] [])
      (find-duplicate [_ _type _hash _opts] (read nil))
      (store-status [_] {:status :ok})
      (reset-store! [_] nil))))

(def ^:private window 60000)

(defn- with-store
  "Install one switchable store in the :carto slot, starting in INITIAL-MODE,
   and call F with {:mode :sent :written :clock} (all atoms) under a 150ms
   deadline, a threshold of one and a stepped clock."
  [initial-mode f]
  (let [mode    (atom initial-mode)
        sent    (atom 0)
        written (atom 0)
        clock   (atom 1000)
        release (promise)
        store   (switchable-store mode release sent written)]
    (try
      (ports/with-ports {:memory/store (fn [_slot] store)}
        (binding [deadline/*read-deadline-ms*   150
                  deadline/*search-deadline-ms* 150
                  breaker/*window-ms*           window
                  breaker/*threshold*           1
                  breaker/*now*                 (fn [] @clock)]
          (f {:mode mode :sent sent :written written :clock clock})))
      (finally (deliver release :done)))))

(defn- failure
  "ex-data of the ExceptionInfo THUNK must throw, plus how long it took."
  [thunk]
  (let [t0 (System/nanoTime)
        ex (is (thrown? clojure.lang.ExceptionInfo (thunk)))]
    (assoc (ex-data ex) :elapsed-ms (quot (- (System/nanoTime) t0) 1000000))))

(def ^:private reads
  [[:get-entry-by-id    #(facade/get-entry-by-id "snippet-1")]
   [:get-entries-by-ids #(facade/get-entries-by-ids ["a" "b"])]
   [:query-entries      #(facade/query-entries :limit 5)]
   [:query-raw-entries  #(facade/query-raw-entries "p" 5)]
   [:find-duplicate     #(facade/find-duplicate "snippet" "deadbeef")]
   [:search-similar     #(facade/search-similar "resolve-scope")]])

(deftest a-dead-store-costs-one-deadline-per-window
  (with-store :dead
    (fn [{:keys [sent clock]}]
      (testing "the first read waits out its deadline and opens the breaker"
        (let [data (failure #(facade/get-entry-by-id "snippet-1"))]
          (is (= :carto/vector-store-unresponsive (:error data)))
          (is (nil? (:breaker/open? data)) "this one really was sent")
          (is (>= (:elapsed-ms data) 140))
          (is (= 1 @sent))
          (is (= :open (:state (breaker/snapshot :carto))))))
      (testing "every read after it fails at once, with the same error, unsent"
        (let [t0 (System/nanoTime)]
          (doseq [[op thunk] reads]
            (let [data (failure thunk)]
              (is (= :carto/vector-store-unresponsive (:error data))
                  (str op " keeps the error its callers already handle"))
              (is (= op (:op data)))
              (is (= :carto (:slot data)))
              (is (true? (:breaker/open? data))
                  (str op " says the breaker is open"))
              (is (= :open (:breaker/state data)))
              (is (= window (:breaker/retry-after-ms data)))))
          (is (= 1 @sent) "six more reads, none of them reached the store")
          (is (< (quot (- (System/nanoTime) t0) 1000000) 140)
              "all six together cost less than one deadline")))
      (testing "still inside the window nothing is sent"
        (swap! clock + (dec window))
        (is (= 1 (:breaker/retry-after-ms
                  (failure #(facade/get-entry-by-id "x")))))
        (is (= 1 @sent)))
      (testing "once the window has passed ONE probe is sent; its miss reopens"
        (swap! clock + 1)
        (let [data (failure #(facade/get-entry-by-id "snippet-1"))]
          (is (nil? (:breaker/open? data)))
          (is (>= (:elapsed-ms data) 140)))
        (is (= 2 @sent))
        (doseq [[_op thunk] reads]
          (is (true? (:breaker/open? (failure thunk)))))
        (is (= 2 @sent) "two windows, two reads sent, fifteen asked for")))))

(deftest a-new-store-does-not-inherit-an-open-circuit
  ;; Review H2: the breaker table is keyed by slot name, so a store installed
  ;; after another opened :carto (a reload, or the next test) was refused
  ;; without ever being asked.
  (let [release (promise)
        sent-a  (atom 0)
        sent-b  (atom 0)
        store-a (switchable-store (atom :dead) release sent-a (atom 0))
        store-b (switchable-store (atom :healthy) release sent-b (atom 0))]
    (try
      (binding [deadline/*read-deadline-ms* 150
                breaker/*window-ms*         window
                breaker/*threshold*         1]
        (testing "a dead store opens the :carto circuit"
          (ports/with-ports {:memory/store (fn [_slot] store-a)}
            (failure #(facade/get-entry-by-id "x"))
            (is (= :open (:state (breaker/snapshot :carto))))
            (is (:breaker/open? (failure #(facade/get-entry-by-id "x"))))
            (is (= 1 @sent-a))))
        (testing "a store installed after it is asked, and answers"
          (ports/with-ports {:memory/store (fn [_slot] store-b)}
            (is (= {:id "y"} (facade/get-entry-by-id "y")))
            (is (= 1 @sent-b))
            (is (= :closed (:state (breaker/snapshot :carto))))))
        (testing "a late settle from the old store cannot reopen the new one"
          (let [now-owner (breaker/owner :carto)]
            (is (some? now-owner))
            (breaker/settle! :carto :expired 0 ::some-earlier-store)
            (is (identical? now-owner (breaker/owner :carto)))
            (is (= :closed (:state (breaker/snapshot :carto)))))))
      (finally (deliver release :done)))))

(deftest recovery-closes-the-breaker
  (with-store :dead
    (fn [{:keys [mode sent clock]}]
      (failure #(facade/get-entry-by-id "snippet-1"))
      (is (= :open (:state (breaker/snapshot :carto))))
      (reset! mode :healthy)
      (testing "a store that came back is not read before the window passes"
        (is (true? (:breaker/open? (failure #(facade/get-entry-by-id "x")))))
        (is (= 1 @sent)))
      (testing "the probe is answered, so the breaker closes"
        (swap! clock + window)
        (is (= {:id "x"} (facade/get-entry-by-id "x")))
        (is (= (assoc breaker/closed :epoch 1) (breaker/snapshot :carto))
            "closed with nothing held against it; it has opened once"))
      (testing "and every read flows again"
        (is (nil? (facade/find-duplicate "snippet" "no-such-hash")))
        (is (= [] (facade/query-entries :limit 5)))
        (is (= [] (facade/search-similar "x")))
        (is (= 5 @sent))))))

(deftest a-healthy-store-is-unaffected
  (with-store :healthy
    (fn [{:keys [sent]}]
      (dotimes [_ 20]
        (is (= {:id "x"} (facade/get-entry-by-id "x")))
        (is (nil? (facade/find-duplicate "snippet" "h"))))
      (is (= 40 @sent) "every read reached the store")
      (is (= breaker/closed (breaker/snapshot :carto))))))

(deftest a-throwing-store-is-not-an-unresponsive-one
  (with-store :throws
    (fn [{:keys [sent]}]
      (dotimes [_ 5]
        (let [data (failure #(facade/get-entry-by-id "x"))]
          (is (= :store/broken (:error data)) "the store's own error, unchanged")
          (is (nil? (:breaker/open? data)))))
      (is (= 5 @sent) "a store that answers with an error is still asked")
      (is (= breaker/closed (breaker/snapshot :carto))))))

(deftest a-probe-that-throws-hands-the-probe-on
  (with-store :dead
    (fn [{:keys [mode clock]}]
      (failure #(facade/get-entry-by-id "x"))
      (swap! clock + window)
      (reset! mode :throws)
      (is (= :store/broken (:error (failure #(facade/get-entry-by-id "x")))))
      (is (= :open (:state (breaker/snapshot :carto)))
          "an error is not an answer, so the breaker stays open")
      (reset! mode :healthy)
      (is (= {:id "x"} (facade/get-entry-by-id "x"))
          "and the next read probes without waiting a second window")
      (is (= :closed (:state (breaker/snapshot :carto)))))))

(deftest only-one-concurrent-caller-probes
  (with-store :dead
    (fn [{:keys [sent clock]}]
      (failure #(facade/get-entry-by-id "x"))
      (swap! clock + window)
      (let [callers (doall
                     (repeatedly 8 #(future
                                      (try (facade/get-entry-by-id "x")
                                           (catch clojure.lang.ExceptionInfo e
                                             (ex-data e))))))
            answers (mapv #(deref % 10000 :hung) callers)]
        (is (not-any? #{:hung} answers))
        (is (every? #(= :carto/vector-store-unresponsive (:error %)) answers))
        (is (= 1 (count (remove :breaker/open? answers)))
            "exactly one caller waited out the deadline")
        (is (= 2 @sent) "the opening read and one probe")))))

(deftest the-threshold-is-configurable
  (with-store :dead
    (fn [{:keys [sent]}]
      (binding [breaker/*threshold* 3]
        (dotimes [_ 3]
          (is (nil? (:breaker/open? (failure #(facade/get-entry-by-id "x"))))))
        (is (= 3 @sent))
        (is (true? (:breaker/open? (failure #(facade/get-entry-by-id "x")))))
        (is (= 3 @sent))))))

(deftest writes-are-not-gated
  (with-store :dead
    (fn [{:keys [written]}]
      (failure #(facade/get-entry-by-id "x"))
      (is (= :open (:state (breaker/snapshot :carto))))
      (facade/delete-entry! "x")
      (is (= 1 @written)
          "a write still goes to the store while reads are refused"))))

(deftest the-defaults-are-sane
  (is (= 1 breaker/threshold) "one missed deadline opens: one deadline per window")
  (is (= 60000 breaker/window-ms))
  (is (pos? breaker/*threshold*))
  (is (pos? breaker/*window-ms*)))
