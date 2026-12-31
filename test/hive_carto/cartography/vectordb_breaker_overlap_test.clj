;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.vectordb-breaker-overlap-test
  "The breaker when reads do NOT arrive one after the other: a caller that
   gives up before its deadline, a read that settles after the slot it was
   admitted into has opened and recovered, a search whose silence is the
   embedder's, and a probe that never gets to run.

   Every test binds a slot table of its own. The thunk-level tests use slots
   no production code names; the facade-level ones go through :carto, which
   the facade hard-codes, in that private table."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-carto.cartography.store-breaker :as breaker]
            [hive-carto.cartography.vectordb-deadline :as deadline]
            [hive-carto.cartography.vectordb-facade :as facade]
            [hive-carto.runtime.ports :as ports]
            [hive-spi.memory.ports :as memory]))

(use-fixtures :each
  (fn [run]
    (binding [breaker/*slots* (atom {})]
      (run))))

(defn- failure
  "ex-data of the ExceptionInfo THUNK must throw."
  [thunk]
  (ex-data (is (thrown? clojure.lang.ExceptionInfo (thunk)))))

(defn- store-thunk
  "A read that counts itself in SENT and then does what MODE says at the
   moment it is sent: :dead parks until RELEASE, :healthy answers."
  [mode release sent]
  (fn []
    (swap! sent inc)
    (case @mode
      :dead    (do (deref release 60000 :never-released) :late)
      :healthy :answer)))

(defn- abandoned-call
  "Start one read of SLOT on its own thread, the way a caller with a budget
   of BUDGET-MS does (tools/invoke-with-timeout): wait that long, then cancel
   it. Returns once the caller has been cancelled."
  [slot thunk budget-ms]
  (let [caller (future (try (deadline/with-deadline slot :get :read thunk)
                            (catch Throwable t t)))]
    (Thread/sleep (long budget-ms))
    (future-cancel caller)))

(deftest a-caller-that-gives-up-early-still-opens-a-dead-slot
  (let [mode (atom :dead) release (promise) sent (atom 0)
        thunk (store-thunk mode release sent)]
    (try
      (binding [deadline/*read-deadline-ms* 400
                breaker/*window-ms*         60000
                breaker/*threshold*         1]
        (testing "ten callers in a row, each gone after 100ms of a 400ms deadline"
          (dotimes [_ 10]
            (abandoned-call ::dead thunk 100))
          (is (= :open (:state (breaker/snapshot ::dead)))
              "the read nobody waited for still missed its deadline")
          (is (<= @sent 6)
              (str "one deadline of silence opens the slot; " @sent
                   " of ten reads reached the store")))
        (testing "and the next read is refused unsent"
          (let [before @sent
                data   (failure #(deadline/with-deadline ::dead :get :read thunk))]
            (is (= :carto/vector-store-unresponsive (:error data)))
            (is (true? (:breaker/open? data)))
            (is (= before @sent)))))
      (finally (deliver release :done)))))

(deftest a-caller-that-gives-up-on-a-slow-healthy-store-opens-nothing
  (let [sent  (atom 0)
        thunk (fn [] (swap! sent inc) (Thread/sleep 150) :answer)]
    (binding [deadline/*read-deadline-ms* 600
              breaker/*threshold*         1]
      (dotimes [_ 3]
        (abandoned-call ::slow thunk 30))
      (Thread/sleep 900)
      (is (= 3 @sent))
      (is (= :closed (:state (breaker/snapshot ::slow)))
          "each abandoned read was answered inside its deadline")
      (is (zero? (:failures (breaker/snapshot ::slow))))
      (is (= :answer (deadline/with-deadline ::slow :get :read thunk))))))

(deftest a-read-from-before-the-outage-cannot-reopen-a-recovered-slot
  ;; The reviewer's timeline, with two read deadlines so that both reads are
  ;; conclusive for the slot: the long one is admitted first, the short one
  ;; opens the slot, the store recovers and the probe closes it, and only
  ;; then does the long one expire.
  (let [mode (atom :dead) release (promise) sent (atom 0)
        thunk (store-thunk mode release sent)]
    (try
      (binding [breaker/*window-ms* 200
                breaker/*threshold* 1]
        (let [old (future (binding [deadline/*read-deadline-ms* 700]
                            (try (deadline/with-deadline ::stale :get :read thunk)
                                 (catch clojure.lang.ExceptionInfo e (ex-data e)))))]
          (Thread/sleep 30)
          (binding [deadline/*read-deadline-ms* 100]
            (is (nil? (:breaker/open?
                       (failure #(deadline/with-deadline ::stale :get :read thunk))))))
          (is (= :open (:state (breaker/snapshot ::stale))))
          (reset! mode :healthy)
          (Thread/sleep 230)
          (is (= :answer (deadline/with-deadline ::stale :get :read thunk))
              "the probe is answered")
          (is (= :closed (:state (breaker/snapshot ::stale))))
          (is (= :carto/vector-store-unresponsive (:error (deref old 5000 :hung)))
              "the old read does expire")
          (is (= :closed (:state (breaker/snapshot ::stale)))
              "but it was admitted before the outage the slot has since recovered from")
          (is (= :answer (deadline/with-deadline ::stale :get :read thunk)))))
      (finally (deliver release :done)))))

(deftest a-probe-that-cannot-be-launched-does-not-strand-the-slot
  (let [mode (atom :dead) release (promise) sent (atom 0) clock (atom 1000)
        thunk (store-thunk mode release sent)]
    (try
      (binding [deadline/*read-deadline-ms* 100
                breaker/*window-ms*         60000
                breaker/*threshold*         1
                breaker/*now*               (fn [] @clock)]
        (failure #(deadline/with-deadline ::launch :get :read thunk))
        (is (= :open (:state (breaker/snapshot ::launch))))
        (swap! clock + 60000)
        (reset! mode :healthy)
        (with-redefs [future-call (fn [_]
                                    (throw (java.util.concurrent.RejectedExecutionException.
                                            "executor exhausted")))]
          (is (thrown? java.util.concurrent.RejectedExecutionException
                       (deadline/with-deadline ::launch :get :read thunk))))
        (is (= :open (:state (breaker/snapshot ::launch)))
            "the probe was handed back, not left in flight forever")
        (swap! clock + 3600000)
        (is (= :answer (deadline/with-deadline ::launch :get :read thunk))
            "so the next read probes, is answered, and closes the slot")
        (is (= :closed (:state (breaker/snapshot ::launch)))))
      (finally (deliver release :done)))))

;;; ============================================================================
;;; Search has a circuit of its own
;;; ============================================================================

(defn- split-store
  "A :carto store whose point reads and searches behave independently, per
   the atoms READ-MODE and SEARCH-MODE (:dead parks until RELEASE, :healthy
   answers). Reads count themselves in READS, searches in SEARCHES."
  [read-mode search-mode release reads searches]
  (let [act (fn [mode counter answer]
              (swap! counter inc)
              (case @mode
                :dead    (do (deref release 60000 :never-released) answer)
                :healthy answer))]
    (reify
      memory/IMemoryStore
      (get-entry [_ id] (act read-mode reads {:id id}))
      (query-entries [_ _opts] (act read-mode reads []))
      (find-duplicate [_ _type _hash _opts] (act read-mode reads nil))
      (search-similar [_ _query _opts] (act search-mode searches [])))))

(defn- with-split-store
  [read-mode search-mode f]
  (let [rm (atom read-mode) sm (atom search-mode)
        reads (atom 0) searches (atom 0) clock (atom 1000)
        release (promise)
        store (split-store rm sm release reads searches)]
    (try
      (ports/with-ports {:memory/store (fn [_slot] store)}
        (binding [deadline/*read-deadline-ms*   150
                  deadline/*search-deadline-ms* 150
                  breaker/*window-ms*           60000
                  breaker/*threshold*           1
                  breaker/*now*                 (fn [] @clock)]
          (f {:read-mode rm :search-mode sm :reads reads :searches searches
              :clock clock})))
      (finally (deliver release :done)))))

(deftest a-hung-search-does-not-refuse-point-reads
  (with-split-store :healthy :dead
    (fn [{:keys [reads searches]}]
      (testing "a search that misses its deadline, as a hung embedder makes it"
        (let [data (failure #(facade/search-similar "resolve-scope"))]
          (is (= :carto/vector-store-unresponsive (:error data)))
          (is (nil? (:breaker/open? data)))
          (is (= 1 @searches))))
      (testing "leaves the store's point reads alone"
        (is (= {:id "x"} (facade/get-entry-by-id "x")))
        (is (nil? (facade/find-duplicate "snippet" "h")))
        (is (= [] (facade/query-entries :limit 5)))
        (is (= 3 @reads))
        (is (= :closed (:state (breaker/snapshot :carto)))))
      (testing "while the next search is refused unsent, by the search circuit"
        (let [data (failure #(facade/search-similar "resolve-scope"))]
          (is (= :carto/vector-store-unresponsive (:error data)))
          (is (true? (:breaker/open? data)))
          (is (= [:carto :search] (:breaker/circuit data)))
          (is (= :carto (:slot data)))
          (is (= 1 @searches))))
      (testing "and an answered read does not let searches flap back in"
        (is (= {:id "y"} (facade/get-entry-by-id "y")))
        (is (true? (:breaker/open? (failure #(facade/search-similar "q")))))
        (is (= 1 @searches))))))

(deftest only-searches-against-a-dead-store-still-cost-one-deadline-per-window
  (with-split-store :dead :dead
    (fn [{:keys [searches clock]}]
      (failure #(facade/search-similar "q"))
      (dotimes [_ 5]
        (is (true? (:breaker/open? (failure #(facade/search-similar "q"))))))
      (is (= 1 @searches))
      (swap! clock + 60000)
      (is (nil? (:breaker/open? (failure #(facade/search-similar "q"))))
          "one probe per window")
      (is (true? (:breaker/open? (failure #(facade/search-similar "q")))))
      (is (= 2 @searches)))))

(deftest a-dead-store-refuses-searches-too
  (with-split-store :dead :healthy
    (fn [{:keys [searches]}]
      (failure #(facade/get-entry-by-id "x"))
      (let [data (failure #(facade/search-similar "q"))]
        (is (true? (:breaker/open? data)))
        (is (= :carto (:breaker/circuit data))))
      (is (zero? @searches)))))

(deftest a-search-that-takes-the-slot-probe-and-hangs-hands-it-back
  (with-split-store :dead :dead
    (fn [{:keys [read-mode reads clock]}]
      (failure #(facade/get-entry-by-id "x"))
      (is (= :open (:state (breaker/snapshot :carto))))
      (swap! clock + 60000)
      (reset! read-mode :healthy)
      (testing "the search probes the slot; its silence proves nothing about it"
        (is (nil? (:breaker/open? (failure #(facade/search-similar "q")))))
        (is (= :open (:state (breaker/snapshot :carto)))
            "not :half-open: no probe is in flight any more"))
      (testing "so the next point read probes at once and closes the slot"
        (is (= {:id "x"} (facade/get-entry-by-id "x")))
        (is (= :closed (:state (breaker/snapshot :carto))))
        (is (= 2 @reads))))))

(deftest an-answered-search-closes-both-circuits
  (with-split-store :dead :dead
    (fn [{:keys [read-mode search-mode clock]}]
      (failure #(facade/get-entry-by-id "x"))
      (failure #(facade/get-entry-by-id "x"))
      (swap! clock + 60000)
      (reset! read-mode :healthy)
      (reset! search-mode :healthy)
      (is (= [] (facade/search-similar "q")))
      (is (= :closed (:state (breaker/snapshot :carto))))
      (is (= :closed (:state (breaker/snapshot [:carto :search])))))))
