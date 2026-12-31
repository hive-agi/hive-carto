(ns hive-carto.cartography.handlers.worker-liveness-test
  "A claimed scan whose worker died is recovered, and cancel frees its slot.

   The wedge: a worker claimed a queue item and then stopped reporting. The
   row read `running` forever and `cancel` answered `already-claimed`. Every
   test here drives the pure CAS seam on an injected atom, or `scan-state`
   itself under an isolating fixture, so no live coordinator is involved."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [clojure.test.check.generators :as gen]
            [hive-carto.cartography.handlers.admin :as admin]
            [hive-carto.cartography.handlers.scan-run :as scan-run]
            [hive-carto.cartography.handlers.scan-state :as sstate]
            [hive-carto.cartography.handlers.worker-liveness :as liveness]
            [hive-test.trifecta :refer [deftrifecta]]
            [clojure.data.json :as json]))

(def pid "wedged-fixture")

(def timeout-ms 1000)

(defn- isolate-scan-state [test-fn]
  (let [prior @sstate/scan-state]
    (try
      (reset! sstate/scan-state {})
      (test-fn)
      (finally
        (reset! sstate/scan-state prior)))))

(use-fixtures :each isolate-scan-state)

(defn- claimed-state
  "A claimed scan whose worker last reported at `seen-at`."
  [status seen-at]
  (-> (sstate/new-queue-state "scan-1" 100 timeout-ms)
      (assoc :status status :claimed-at 200 :started-at 200)
      (cond-> seen-at (assoc :worker-seen-at seen-at))))

;; ---------------------------------------------------------------------------
;; The verdict, as a property over every status and silence
;; ---------------------------------------------------------------------------

(def verdict-seed-gen
  (gen/tuple (gen/elements [:queued :scheduled :claimed :running
                            :done :error :cancelled :timed-out :interrupted])
             (gen/choose 0 3000)))

(defn reap-verdict
  "Reap `[status silent-ms]` at now = 10000 and report what happened."
  [[status silent]]
  (let [now      10000
        state*   (atom {pid (claimed-state status (- now silent))})
        persists (atom [])
        outcome  (liveness/reap-dead-worker!*
                  state* (fn [p s] (swap! persists conj [p s]))
                  pid "scan-1" now timeout-ms :recover)]
    {:status  status
     :silent  silent
     :outcome outcome
     :after   (get @state* pid)
     :persists @persists}))

(defn reap-verdict-sound?
  [{:keys [status silent outcome after persists]}]
  (let [claimed? (contains? liveness/claimed-statuses status)
        dead?    (and claimed? (>= silent timeout-ms))]
    (if dead?
      (and (:reaped? outcome)
           (= :error (:status after))
           (= "scan-1" (:scan-id after))
           (= silent (:worker-silent-ms after))
           (= 1 (count persists)))
      (and (false? (:reaped? outcome))
           (= status (:status after))
           (empty? persists)))))

(deftrifecta dead-worker-verdict
  hive-carto.cartography.handlers.worker-liveness-test/reap-verdict
  {:golden-path   "test/golden/cartography/dead-worker-verdict.edn"
   :cases         {:running-silent-past-timeout [:running 1500]
                   :claimed-silent-exactly-timeout [:claimed 1000]
                   :running-recently-seen [:running 10]
                   :queued-is-not-a-claim [:queued 3000]
                   :done-is-terminal [:done 3000]}
   :gen           verdict-seed-gen
   :pred          reap-verdict-sound?
   :property-type :pred
   :num-tests     200
   :mutations     [["reaps-a-live-worker"
                    (fn [result] (assoc-in result [:outcome :reaped?] true))]
                   ["forgets-the-persist"
                    (fn [result] (assoc result :persists []))]]})

;; ---------------------------------------------------------------------------
;; Identity: a stale caller never touches a newer dispatch
;; ---------------------------------------------------------------------------

(deftest a-stale-identity-cannot-reap-a-newer-dispatch
  (let [state* (atom {pid (claimed-state :running 0)})
        before @state*]
    (is (= :superseded
           (:reason (liveness/reap-dead-worker!*
                     state* (fn [_ _] nil) pid "old-id" 10000 timeout-ms :recover))))
    (is (= before @state*))))

(deftest a-missing-state-is-not-reaped
  (is (= :missing
         (:reason (liveness/reap-dead-worker!*
                   (atom {}) (fn [_ _] nil) pid nil 10000 timeout-ms :recover)))))

(deftest a-claim-with-no-heartbeat-is-never-judged
  (testing "a legacy seed or polyglot leg carries no :worker-seen-at, so there
            is no evidence of death and a long scan must not be killed"
    (let [state (dissoc (claimed-state :running nil) :worker-seen-at)]
      (is (false? (liveness/worker-dead? state 999999999 timeout-ms)))
      (is (nil? (liveness/worker-silent-ms state 999999999))))))

;; ---------------------------------------------------------------------------
;; scan-state wiring: heartbeat, watchdog, in-flight, cancel
;; ---------------------------------------------------------------------------

(deftest the-beat-keeps-a-running-scan-alive
  (reset! sstate/scan-state {pid (claimed-state :running 0)})
  (is (= 5000 (:worker-seen-at (sstate/touch-worker-seen! pid "scan-1" 5000)))
      "a running scan is beaten, not only a queued one")
  (is (false? (liveness/worker-dead? (get @sstate/scan-state pid) 5500 timeout-ms)))
  (reset! sstate/scan-state
          {pid (assoc (claimed-state :running 0) :status :done)})
  (is (nil? (sstate/touch-worker-seen! pid "scan-1" 5000))
      "a terminal scan is never beaten back to life"))

(deftest a-dead-claimed-worker-is-recovered-and-the-scope-redispatchable
  (with-redefs [sstate/persist-and-stamp! (fn [_ s] {:ok s})]
    (reset! sstate/scan-state {pid (claimed-state :running 0)})
    (is (false? (sstate/scan-in-flight? pid))
        "silent past its timeout: no longer in flight")
    (is (= :error (:status (get @sstate/scan-state pid))))
    (is (nil? (sstate/recover-dead-worker! pid))
        "recovery is idempotent: the second caller loses")
    (reset! sstate/scan-state
            {pid (claimed-state :running (System/currentTimeMillis))})
    (is (true? (sstate/scan-in-flight? pid))
        "a worker that reported just now keeps its slot")))

(deftest cancel-of-a-live-claim-is-still-refused
  (let [state* (atom {pid (claimed-state :running 9900)})
        result (sstate/cancel-queued!* state* pid "scan-1" 10000)]
    (is (false? (:cancelled? result)))
    (is (= :already-claimed (:reason result)))
    (is (= :running (:status (get @state* pid))))))

(deftest cancel-of-a-wedged-claim-frees-the-slot
  (testing "the acceptance: cancel of a wedged claim actually frees the slot,
            where it used to answer already-claimed forever"
    (let [state*  (atom {pid (claimed-state :running 0)})
          result  (sstate/cancel-queued!* state* pid "scan-1" 10000)
          after   (get @state* pid)]
      (is (true? (:cancelled? result)))
      (is (= :cancelled (:status after)))
      (is (= "scan-1" (:scan-id after)))
      (is (= 10000 (:worker-silent-ms after)))
      (is (not (contains? #{:queued :scheduled :claimed :running}
                          (:status after)))))))

(deftest admin-cancel-recovers-a-wedged-claim
  (with-redefs [sstate/persist-and-stamp! (fn [_ s] {:ok s})]
    (reset! sstate/scan-state {pid (claimed-state :running 0)})
    (let [result (admin/handle-cancel {:scope pid})
          body   (clojure.data.json/read-str (:text result) :key-fn keyword)]
      (is (true? (:cancelled body)))
      (is (= "cancelled" (:reason body)))
      (is (= :cancelled (:status (get @sstate/scan-state pid)))))))

(deftest the-dispatch-heartbeat-reaches-a-claimed-job
  (testing "start-queue-heartbeat! hands the touch every job, and the touch now
            accepts the claimed ones"
    (reset! sstate/scan-state {pid (claimed-state :running 0)})
    (let [beaten (promise)
          stop!  (scan-run/start-queue-heartbeat!
                  (fn [p s now]
                    (sstate/touch-worker-seen! p s now)
                    (deliver beaten true))
                  [{:project-id pid :scan-id "scan-1"}]
                  20 (Thread/currentThread))
          seen   (deref beaten 2000 ::timeout)]
      (stop!)
      (is (true? seen))
      (is (pos? (:worker-seen-at (get @sstate/scan-state pid)))))))
