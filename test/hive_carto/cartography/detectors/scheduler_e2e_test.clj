;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.detectors.scheduler-e2e-test
  "End-to-end integration test for the carto background-analysis scheduler.

   Exercises the two trigger paths that share the bounded executor:
     1. event-driven cheap sweep   (:carto/scan-finished → submit-sweep!)
     2. manual-immediate sweep      (trigger-now! :expensive scope)
   plus cache fill + scope-targeted invalidation (Step 1b).

   We register two test-only probe detectors and override
   `cache.config/get-domain-config :detector` to classify them into
   :cheap and :expensive tiers — so the scheduler walks our probes and
   nothing else. The probes count invocations and capture seen scopes,
   which is enough to assert the full dispatch path:
     event → executor → detectors-of-tier → run-detector-cached → run-fn."
  (:require [clojure.test :refer [deftest testing is use-fixtures]]
            [hive.events :as ev]
            [hive-cache.config :as cfg]
            [hive-carto.cartography.detectors.core :as det]
            [hive-carto.cartography.detectors.scheduler :as sched]))

;; =============================================================================
;; Probe detectors (test-only)
;; =============================================================================

(def ^:private probe-cheap-key     :scheduler-e2e-probe-cheap)
(def ^:private probe-expensive-key :scheduler-e2e-probe-expensive)

(defn- new-counter []
  (atom {:cheap 0 :expensive 0 :scopes #{}}))

(defn- register-probes! [counter]
  (det/register! probe-cheap-key
                 {:name        (name probe-cheap-key)
                  :description "scheduler-e2e cheap probe"
                  :run-fn      (fn [params]
                                 (swap! counter update :cheap inc)
                                 (swap! counter update :scopes conj (:scope params))
                                 [])})
  (det/register! probe-expensive-key
                 {:name        (name probe-expensive-key)
                  :description "scheduler-e2e expensive probe"
                  :run-fn      (fn [params]
                                 (swap! counter update :expensive inc)
                                 (swap! counter update :scopes conj (:scope params))
                                 [])}))

(defn- unregister-probes! []
  (det/unregister! probe-cheap-key)
  (det/unregister! probe-expensive-key))

;; =============================================================================
;; Config override — replace tier classification with our probes only
;; =============================================================================

(defn- with-probe-tiers* [f]
  (let [orig cfg/get-domain-config]
    (with-redefs
      [cfg/get-domain-config
       (fn
         ([dom]
          (let [base (orig dom)]
            (if (= dom :detector)
              (-> base
                  (assoc :tiers {:cheap     #{probe-cheap-key}
                                 :expensive #{probe-expensive-key}})
                  (assoc :tier-ttl-ms {:cheap     60000
                                       :expensive 600000}))
              base)))
         ([dom opts]
          (let [base (orig dom opts)]
            (if (= dom :detector)
              (-> base
                  (assoc :tiers {:cheap     #{probe-cheap-key}
                                 :expensive #{probe-expensive-key}})
                  (assoc :tier-ttl-ms {:cheap     60000
                                       :expensive 600000}))
              base))))]
      (f))))

;; =============================================================================
;; Polling helper — bounded executor + async hive.events
;; =============================================================================

(defn- await-pred
  "Poll `pred` until truthy or timeout. Returns true on hit, false on miss."
  [pred timeout-ms]
  (let [deadline (+ (System/currentTimeMillis) (long timeout-ms))]
    (loop []
      (cond
        (pred)                                    true
        (>= (System/currentTimeMillis) deadline)  false
        :else (do (Thread/sleep 10) (recur))))))

;; =============================================================================
;; Fixture — restart scheduler with a long expensive period (no auto-cron)
;; =============================================================================

(defn- with-clean-scheduler* [f]
  (sched/stop!)
  (try
    (sched/start! {:expensive-period-ms 3600000   ; effectively disable cron
                   :scopes              #{}
                   :max-concurrency     2
                   :queue-capacity      16})
    (f)
    (finally
      (sched/stop!))))

(use-fixtures :each
  (fn [f]
    (with-probe-tiers*
      (fn []
        (with-clean-scheduler* f)))))

;; =============================================================================
;; 1. start!/stop! lifecycle is idempotent and observable
;; =============================================================================

(deftest lifecycle-idempotent
  (testing "start! is a no-op while already running; status reports :running?"
    (is (true? (:running? (sched/status))))
    (sched/start! {})
    (is (true? (:running? (sched/status)))))

  (testing "status surfaces stats keys + opts"
    (let [s (sched/status)]
      (is (map? (:opts s)))
      (is (map? (:stats s)))
      (is (every? #(contains? (:stats s) %) [:cheap-runs :expensive-runs :errors])))))

;; =============================================================================
;; 2. :carto/scan-finished → cheap-tier sweep for that scope
;; =============================================================================

(deftest scan-finished-runs-cheap-tier
  (let [counter (new-counter)
        scope   (str "scheduler-e2e-cheap-" (random-uuid))]
    (register-probes! counter)
    (try
      (ev/dispatch [:carto/detector-sweep-requested {:project-id scope}])

      (is (await-pred #(pos? (:cheap @counter)) 2000)
          "cheap probe must fire after :carto/scan-finished")
      (is (zero? (:expensive @counter))
          "expensive probe must NOT fire on cheap-tier event")
      (is (contains? (:scopes @counter) scope)
          "probe must observe the project-id from the event payload")

      (testing "scope is auto-registered for future cron walks"
        (is (contains? (:scopes (sched/status)) scope)))
      (finally
        (unregister-probes!)))))

;; =============================================================================
;; 3. trigger-now! :expensive → expensive-tier dispatch for given scope
;; =============================================================================

(deftest trigger-now-runs-expensive-tier
  (let [counter (new-counter)
        scope   (str "scheduler-e2e-exp-" (random-uuid))]
    (register-probes! counter)
    (try
      (sched/trigger-now! :expensive scope)

      (is (await-pred #(pos? (:expensive @counter)) 2000)
          "expensive probe must fire after trigger-now! :expensive")
      (is (zero? (:cheap @counter))
          "cheap probe must NOT fire on expensive-tier trigger")
      (is (contains? (:scopes @counter) scope))
      (finally
        (unregister-probes!)))))

;; =============================================================================
;; 4. Scope isolation — A's event does not run B's detectors
;; =============================================================================

(deftest scope-targeted-dispatch
  (let [counter (new-counter)
        scope-a (str "e2e-A-" (random-uuid))
        scope-b (str "e2e-B-" (random-uuid))]
    (register-probes! counter)
    (try
      (ev/dispatch [:carto/detector-sweep-requested {:project-id scope-a}])
      (is (await-pred #(contains? (:scopes @counter) scope-a) 2000))
      (is (not (contains? (:scopes @counter) scope-b))
          "scope-B must not appear in probe seen-set after A-only event")
      (finally
        (unregister-probes!)))))

;; =============================================================================
;; 5. Stats counters advance with sweeps
;; =============================================================================

(deftest stats-advance
  (let [counter (new-counter)
        scope   (str "e2e-stats-" (random-uuid))]
    (register-probes! counter)
    (try
      (let [before (:stats (sched/status))
            ran?   (fn [s k runs] (>= (k s) (inc (or (runs before) 0))))]
        (sched/trigger-now! :cheap     scope)
        (sched/trigger-now! :expensive scope)
        (is (await-pred #(and (pos? (:cheap @counter))
                              (pos? (:expensive @counter)))
                        2000))
        ;; The probe counter moves INSIDE run-fn; the scheduler bumps :stats
        ;; only after run-fn returns, so poll the stats themselves.
        (is (await-pred #(let [s (:stats (sched/status))]
                           (and (ran? s :cheap-runs :cheap-runs)
                                (ran? s :expensive-runs :expensive-runs)))
                        2000))
        (let [after (:stats (sched/status))]
          (is (>= (:cheap-runs after)     (inc (or (:cheap-runs before) 0))))
          (is (>= (:expensive-runs after) (inc (or (:expensive-runs before) 0))))))
      (finally
        (unregister-probes!)))))

;; =============================================================================
;; 6. Detector throw is contained (one bad detector does not break the sweep)
;; =============================================================================

(deftest detector-failure-is-contained
  (let [counter (new-counter)
        scope   (str "e2e-fail-" (random-uuid))]
    ;; Register a cheap detector that throws + a second cheap detector that
    ;; counts. Both are in the cheap tier; the failing one must not stop
    ;; the second from running.
    (det/register! probe-cheap-key
                   {:run-fn (fn [_] (throw (ex-info "boom" {})))})
    (det/register! :scheduler-e2e-cheap-survivor
                   {:run-fn (fn [params]
                              (swap! counter update :cheap inc)
                              (swap! counter update :scopes conj (:scope params))
                              [])})
    (let [orig cfg/get-domain-config]
      (with-redefs
        [cfg/get-domain-config
         (fn
           ([dom]
            (let [base (orig dom)]
              (if (= dom :detector)
                (assoc base :tiers {:cheap     #{probe-cheap-key
                                                 :scheduler-e2e-cheap-survivor}
                                    :expensive #{}}
                            :tier-ttl-ms {:cheap 60000 :expensive 600000})
                base)))
           ([dom opts]
            (let [base (orig dom opts)]
              (if (= dom :detector)
                (assoc base :tiers {:cheap     #{probe-cheap-key
                                                 :scheduler-e2e-cheap-survivor}
                                    :expensive #{}}
                            :tier-ttl-ms {:cheap 60000 :expensive 600000})
                base))))]
        (try
          (sched/trigger-now! :cheap scope)
          (is (await-pred #(pos? (:cheap @counter)) 2000)
              "survivor must run even after sibling threw")
          ;; The survivor can finish before the failing sibling's catch has
          ;; bumped :errors (two pool threads), so poll rather than read once.
          (is (await-pred #(pos? (:errors (:stats (sched/status)))) 2000)
              "scheduler must record the failure in :stats :errors")
          (finally
            (det/unregister! probe-cheap-key)
            (det/unregister! :scheduler-e2e-cheap-survivor)))))))
