(ns hive-carto.cartography.handlers.scan-liveness-test
  "Durable queue identity, cancellation, timeout, and restart recovery."
  (:require [clojure.data.json :as json]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [clojure.test.check.generators :as gen]
            [hive-carto.cartography.handlers.admin :as admin]
            [hive-carto.cartography.handlers.scan-run :as scan-run]
            [hive-carto.cartography.handlers.scan-state :as sstate]
            [hive-carto.cartography.handlers.status-view :as status-view]
            [hive-carto.cartography.test-support.carto-sandbox :as sandbox]
            [hive-test.trifecta :refer [deftrifecta]]
            [malli.core :as m]))

(def test-project "scan-liveness-fixture")

(defn- isolate-scan-state [test-fn]
  (let [prior @sstate/scan-state]
    (try
      (reset! sstate/scan-state {})
      (test-fn)
      (finally
        (reset! sstate/scan-state prior)))))

(use-fixtures :each isolate-scan-state)

(def queue-seed-gen
  (gen/tuple (gen/such-that seq gen/string-alphanumeric)
             gen/nat
             (gen/choose 1 600000)))

(defn queue-state-from-seed
  [[scan-id queued-at timeout-ms]]
  (sstate/new-queue-state scan-id queued-at timeout-ms))

(defn queue-state-valid?
  [state]
  (m/validate sstate/QueueState state))

(deftrifecta queue-state-contract
  hive-carto.cartography.handlers.scan-liveness-test/queue-state-from-seed
  {:gen           queue-seed-gen
   :pred          queue-state-valid?
   :property-type :pred
   :num-tests     200})

(defn- parse-result [result]
  (json/read-str (:text result) :key-fn keyword))

(defn- lifecycle-deps [calls]
  {:expand-scope-list     (fn [scopes]
                            (swap! calls update :expand (fnil inc 0))
                            scopes)
   :scan-in-flight?       sstate/scan-in-flight?
   :queue-active?         sstate/queue-active?
   :mark-scheduled!       sstate/mark-scheduled!
   :mark-queue-position!  sstate/mark-queue-position!
   :claim-queued!         sstate/claim-queued!
   :fail-queued!          sstate/fail-queued!
   :mark-fanned-out!      sstate/mark-fanned-out!
   :verify-carto-backend! (fn [_]
                            (swap! calls update :verify (fnil inc 0)))
   :seed-running!         (fn [_]
                            (swap! calls update :legacy-seed (fnil inc 0)))
   :run-scopes!           (fn [scopes _]
                            (swap! calls update :run into scopes))})

(deftest queue-is-persisted-before-submit-and-status-exposes-age
  (let [result
        (sandbox/run!
         {:tree {} :git nil}
         (fn [_]
           (let [observed-at-submit (atom nil)
                 captured           (atom nil)
                 response
                 (parse-result
                  (scan-run/handle-scan*
                   {:resolve-scope-list (constantly [test-project])
                    :scan-in-flight? sstate/scan-in-flight?
                    :mark-scheduled! sstate/mark-scheduled!
                    :run-scan-async! (fn [_ _] nil)
                    :submit! (fn [thunk]
                               ;; Prove the queue row is already durable when
                               ;; submission begins, not merely atom-visible.
                               (reset! captured thunk)
                               (reset! sstate/scan-state {})
                               (reset! observed-at-submit
                                       (sstate/hydrate-state! test-project)))}
                   {:scope test-project}))
                 queued @observed-at-submit
                 view   (status-view/render
                         test-project queued
                         {:now-ms (+ (:queued-at queued) 2500)})]
             (swap! sstate/scan-state dissoc test-project)
             {:response response
              :queued queued
              :view view
              :submitted? (fn? @captured)})))]
    (is (= :ok (:status result)) (pr-str result))
    (let [{:keys [response queued view submitted?]} (:value result)]
      (is submitted?)
      (is (= "started" (:status response)))
      (is (= (:scan-id queued) (:scan-id response)))
      (is (= :queued (:status queued)))
      (is (= "queued" (:status view)))
      (is (= 2500 (:queue-age-ms view)))
      (is (false? (:queue-stale? view))))
    (is (every? true? (vals (:teardown result))))))

(deftest persistence-failure-never-submits-worker
  (let [submitted? (atom false)]
    (with-redefs [sstate/persist-state!
                  (fn [_ _]
                    {:err :fixture/persist-failed
                     :data {:reason "fixture refusal"}})]
      (is (thrown-with-msg?
           clojure.lang.ExceptionInfo
           #"durable queue state"
           (scan-run/handle-scan*
            {:resolve-scope-list (constantly [test-project])
             :scan-in-flight? sstate/scan-in-flight?
             :mark-scheduled! sstate/mark-scheduled!
             :run-scan-async! (fn [_ _] nil)
             :submit! (fn [_] (reset! submitted? true))}
            {:scope test-project}))))
    (is (false? @submitted?))))

(deftest cancel-before-worker-claim-persists-and-prevents-scan
  (let [result
        (sandbox/run!
         {:tree {} :git nil}
         (fn [_]
           (let [captured (atom nil)
                 calls    (atom {:run []})
                 response
                 (parse-result
                  (scan-run/handle-scan*
                   {:resolve-scope-list (constantly [test-project])
                    :scan-in-flight? sstate/scan-in-flight?
                    :mark-scheduled! sstate/mark-scheduled!
                    :run-scan-async!
                    (fn [scopes opts]
                      (scan-run/run-scan-async!*
                       (lifecycle-deps calls) scopes opts))
                    :submit! #(reset! captured %)}
                   {:scope test-project}))
                 cancelled (parse-result
                            (admin/handle-cancel
                             {:scope test-project
                              :scan-id (:scan-id response)}))]
             ;; This is the queued thunk captured before cancel. It must see
             ;; the tombstone and return before expansion or scan.
             (@captured)
             (reset! sstate/scan-state {})
             (let [stored (sstate/hydrate-state! test-project)]
               (swap! sstate/scan-state dissoc test-project)
               {:response response
                :cancelled cancelled
                :stored stored
                :calls @calls}))))]
    (is (= :ok (:status result)) (pr-str result))
    (let [{:keys [response cancelled stored calls]} (:value result)]
      (is (= (:scan-id response) (:scan-id stored)))
      (is (true? (:cancelled cancelled)))
      (is (= "queued" (:prior-status cancelled)))
      (is (= "cancelled" (:reason cancelled)))
      (is (= :cancelled (:status stored)))
      (is (= {:run []} calls)
          "cancelled thunk must not expand, verify, seed, or run"))
    (is (every? true? (vals (:teardown result))))))

(deftest old-identity-cannot-cancel-or-claim-a-newer-dispatch
  (let [new-state (sstate/new-queue-state "new-id" 1000 5000)
        state*    (atom {test-project new-state})]
    (is (= :superseded
           (:reason (sstate/cancel-queued!* state* test-project "old-id" 1100))))
    (is (= :superseded
           (:reason (sstate/claim-queued!* state* test-project "old-id" 1100))))
    (is (= new-state (get @state* test-project)))))

(deftest stale-queue-times-out-durably-and-allows-redispatch
  (let [result
        (sandbox/run!
         {:tree {} :git nil}
         (fn [_]
           (let [stale (sstate/new-queue-state "stale-id" 1000 100)]
             (reset! sstate/scan-state {test-project stale})
             (sstate/persist-and-stamp! test-project stale)
             (let [timed-out (sstate/recover-stale-queue! test-project 1100)
                   _         (reset! sstate/scan-state {})
                   stored    (sstate/hydrate-state! test-project)
                   in-flight? (sstate/scan-in-flight? test-project)
                   fresh     (sstate/mark-scheduled! test-project)]
               (swap! sstate/scan-state dissoc test-project)
               {:timed-out timed-out
                :stored stored
                :in-flight? in-flight?
                :fresh fresh}))))]
    (is (= :ok (:status result)) (pr-str result))
    (let [{:keys [timed-out stored in-flight? fresh]} (:value result)]
      (is (= :timed-out (:status timed-out)))
      (is (= :timed-out (:status stored)))
      (is (false? in-flight?))
      (is (= :queued (:status fresh)))
      (is (not= "stale-id" (:scan-id fresh))))
    (is (false? (sstate/queue-stale?
                 (assoc (sstate/new-queue-state "owned" 1000 100)
                        :worker-seen-at 4950)
                 5000))
        "a worker-owned serial queue must not time out behind a long scope.
         The owning worker is RECENT here (50ms silent against a 100ms
         timeout) — the dispatch heartbeat is what keeps it so, however long
         the head scope takes. This assertion used to pass with a
         worker-seen-at of 1050, i.e. 3.9s silent against a 100ms timeout,
         because the field was read as presence rather than recency.")
    (is (every? true? (vals (:teardown result))))))

(deftest a-worker-that-acknowledged-once-and-died-is-recoverable
  ;; The case the suite had no coverage for, and the whole of the wedge:
  ;; mark-queue-position! stamps :worker-seen-at at ENQUEUE to report queue
  ;; position, so on the mainline path the field was always set. Reading it as
  ;; presence made the timeout dead code — a queue could never be recovered
  ;; once a worker had acknowledged it even once, however long ago.
  (let [ack-then-died (assoc (sstate/new-queue-state "acked" 1000 100)
                            :worker-seen-at 1050)]
    (is (true? (sstate/queue-stale? ack-then-died 5000))
        "silent for 3950ms against a 100ms timeout — recoverable")
    (is (false? (sstate/queue-stale? ack-then-died 1100))
        "and not before its own timeout has elapsed"))
  (testing "a queue no worker ever claimed still times out on its age, exactly
            as it did before — the fallback is the queue timestamp"
    (let [never-claimed (sstate/new-queue-state "never" 1000 100)]
      (is (true? (sstate/queue-stale? never-claimed 1100)))
      (is (false? (sstate/queue-stale? never-claimed 1050)))))
  (testing "recovery follows the state machine, and a dead worker's queue now
            reaches :timed-out"
    (let [state* (atom {})]
      (reset! sstate/scan-state
              {test-project (assoc (sstate/new-queue-state "acked" 1000 100)
                                   :worker-seen-at 1050)})
      (with-redefs [sstate/persist-and-stamp! (fn [pid s] (swap! state* assoc pid s))]
        (let [timed-out (sstate/recover-stale-queue! test-project 5000)]
          (is (= :timed-out (:status timed-out)))
          (is (false? (sstate/scan-in-flight? test-project))))))))

;; ============================================================================
;; The dispatch heartbeat — what makes a recency timeout safe
;; ============================================================================

(deftest heartbeat-interval-is-derived-from-the-timeout
  (testing "ten beats inside one claim window, so a live worker is never
            mistaken for a dead one; derived, not configured beside it, so the
            two cannot drift"
    (is (= 30000 (scan-run/heartbeat-interval-ms 300000)))
    (is (= 1000 (scan-run/heartbeat-interval-ms 100))
        "floored at a second — a tiny timeout must not spin the beat")
    (is (= (max 1000 (quot sstate/default-queue-timeout-ms 10))
           (scan-run/heartbeat-interval-ms nil)))))

(deftest a-live-dispatch-beats-for-every-job-still-queued
  (testing "jobs 2..n wait behind job 1 and nothing else would refresh them,
            so the beat covers the whole queue, not just the running scope"
    (let [touched (atom #{})
          stop!   (scan-run/start-queue-heartbeat!
                   (fn [pid scan-id now] (swap! touched conj [pid scan-id (number? now)]))
                   [{:project-id "a" :scan-id "sa"}
                    {:project-id "b" :scan-id "sb"}]
                   20 (Thread/currentThread))]
      (Thread/sleep 120)
      (stop!)
      (is (= #{["a" "sa" true] ["b" "sb" true]} @touched)
          "every job still queued is refreshed, each with a timestamp"))))

(deftest the-beat-refreshes-in-memory-and-never-persists
  (testing "one durable row per queued job per beat would be thousands of
            writes across a 150-project scan, into the store the scan is
            already saturating. Recovery reads the atom, so the beat writes
            only there"
    (let [persists (atom 0)]
      (with-redefs [sstate/persist-and-stamp! (fn [& _] (swap! persists inc))]
        (reset! sstate/scan-state
                {test-project (sstate/new-queue-state "beat-id" 1000 300000)})
        (let [touched (sstate/touch-worker-seen! test-project "beat-id" 9999)]
          (is (= 9999 (:worker-seen-at touched)))
          (is (= 9999 (:worker-seen-at (get @sstate/scan-state test-project)))))
        (is (zero? @persists) "no durable write")
        (is (nil? (sstate/touch-worker-seen! test-project "other-id" 9999))
            "a scan id that no longer owns the slot is refused")))))

(deftest the-beat-stops-when-its-dispatch-dies
  (testing "a beat that outlived its dispatch would make a DEAD worker look
            alive forever — the exact wedge this replaces. It is tied to the
            owner thread's liveness, not to a finally, which a killed thread
            never runs"
    (let [owner (Thread. ^Runnable (fn [] (Thread/sleep 40)))
          beats (atom 0)
          _     (.start owner)
          stop! (scan-run/start-queue-heartbeat!
                 (fn [& _] (swap! beats inc))
                 [{:project-id "a" :scan-id "sa"}] 20 owner)]
      (.join owner)
      (Thread/sleep 120)
      (let [after-death @beats]
        (Thread/sleep 120)
        (is (= after-death @beats)
            "no further beats once the owner thread is gone"))
      (stop!))))

(deftest stopping-the-beat-is-idempotent-and-silences-it
  (let [beats (atom 0)
        stop! (scan-run/start-queue-heartbeat!
               (fn [& _] (swap! beats inc))
               [{:project-id "a" :scan-id "sa"}] 20
               (Thread/currentThread))]
    (Thread/sleep 80)
    (stop!)
    (stop!)
    (let [settled @beats]
      (Thread/sleep 120)
      (is (= settled @beats) "a stopped beat writes nothing more"))))

(deftest boot-recovery-interrupts-every-in-flight-variant
  (let [statuses  [:queued :scheduled :claimed :running]
        rows      (mapv (fn [idx status]
                          [idx (str "pid-" idx)
                           (pr-str {:status status :queued-at 1000})])
                        (range) statuses)
        persisted (atom {})
        result    (sstate/reconcile-orphan-scan-states!*
                   {:query (constantly rows)
                    :persist! #(swap! persisted assoc %1 %2)
                    :detected-at 5000})]
    (is (= 4 (:scanned result)))
    (is (= 4 (count (:interrupted result))))
    (is (= (set statuses)
           (set (map :interrupted-from (vals @persisted)))))
    (is (every? #(= :interrupted (:status %)) (vals @persisted)))))
