(ns hive-carto.cartography.handlers.queued-worker-silence-test
  "A queued scan whose worker acknowledged once and then died looks exactly
   like a queued scan waiting behind a long scope — both are `:queued` with a
   `:worker-seen-at`. What separates them is how long the worker has been
   SILENT, as distinct from how long the queue is OLD.

   These pin that discriminator. It began as a status-view diagnostic only:
   `queue-stale?` read `:worker-seen-at` as presence, so the view could NAME a
   wedge that the state machine would never recover. Both now decide on
   silence — the dispatch heartbeat is what makes that safe for a long serial
   queue — so the field that names the wedge is the field that ends it."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.handlers.status-view :as sv]
            [hive-carto.cartography.handlers.scan-state :as sstate]))

(def ^:private timeout-ms 300000)

(defn- queued
  "A :queued state queued at t=1000, optionally last heard from at `seen-at`."
  [seen-at]
  (cond-> (sstate/new-queue-state "scan-1" 1000 timeout-ms)
    seen-at (assoc :worker-seen-at seen-at)))

(defn- view-at [state now] (sv/render "proj" state {:now-ms now}))

(deftest worker-silence-is-reported-separately-from-queue-age
  (testing "a worker that just checked in is neither silent nor stalled"
    (let [v (view-at (queued 1000) 1100)]
      (is (= 100 (:queue-age-ms v)))
      (is (= 100 (:worker-silent-ms v)))
      (is (false? (:worker-stalled? v)))))

  (testing "a worker heard from recently is not stalled, however OLD the queue"
    ;; This is the case scan-state/queue-stale? protects: a long serial queue.
    (let [now (+ 1000 (* 10 timeout-ms))
          v   (view-at (queued (- now 5000)) now)]
      (is (> (:queue-age-ms v) timeout-ms) "queue is far past its timeout")
      (is (= 5000 (:worker-silent-ms v)))
      (is (false? (:worker-stalled? v))
          "a live worker must not be reported as stalled just because the queue is old")))

  (testing "a worker silent past the timeout IS stalled -- this is the wedge"
    (let [now (+ 1000 (* 2 timeout-ms))
          v   (view-at (queued 1031) now)]   ; acknowledged 31ms in, then nothing
      (is (>= (:worker-silent-ms v) timeout-ms))
      (is (true? (:worker-stalled? v)))
      (is (= 1031 (:worker-seen-at v)))))

  (testing "a queue no worker ever touched reports no silence, only age"
    (let [v (view-at (queued nil) 2000)]
      (is (= 1000 (:queue-age-ms v)))
      (is (nil? (:worker-silent-ms v)))
      (is (nil? (:worker-stalled? v)))
      (is (nil? (:worker-seen-at v))))))

(deftest the-state-machine-now-recovers-what-worker-stalled-reports
  ;; This used to pin the opposite: the view called the wedge stalled and the
  ;; state machine still refused to time it out, because `queue-stale?` read
  ;; `:worker-seen-at` as PRESENCE. The diagnostic could name the wedge and
  ;; nothing could act on it. Both now decide on SILENCE, so the field that
  ;; distinguishes the wedge is also the field that recovers it.
  (let [now   (+ 1000 (* 2 timeout-ms))
        state (queued 1031)
        v     (view-at state now)]
    (is (true? (:worker-stalled? v))
        "worker-stalled? is the field that distinguishes the wedge")
    (is (true? (sstate/queue-stale? state now))
        "and the state machine agrees with it, so recovery can fire")))

(deftest the-view-still-reads-queue-stale-on-age-alone
  ;; The remaining disagreement, and still worth pinning: for a LIVE worker on
  ;; a long queue the view calls :queue-stale? true on age alone while the
  ;; state machine correctly refuses. Recovery follows the state machine; do
  ;; not read :queue-stale? as a recovery signal.
  (let [now   (+ 1000 (* 10 timeout-ms))
        state (queued (- now 5000))          ; heard from 5s ago — alive
        v     (view-at state now)]
    (is (true? (:queue-stale? v))
        "status view calls it stale on age alone")
    (is (false? (:worker-stalled? v))
        "the worker is not silent")
    (is (false? (sstate/queue-stale? state now))
        "and the state machine must not kill a queue behind a long scope")))
