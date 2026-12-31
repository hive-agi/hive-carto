(ns hive-carto.cartography.handlers.scan-throttle-claim-test
  (:require [clojure.test :refer [deftest is]]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-carto.cartography.handlers.scan-run :as run]
            [hive-carto.cartography.handlers.scan-state :as state]))

(defn throttle-before-claim
  "Hold heap admission while a worker owns the dispatch, then cancel or admit."
  [cancel?]
  (let [pid "throttled-fixture"
        sid "scan-1"
        states (atom {pid (state/new-queue-state sid (System/currentTimeMillis) 300000)})
        entered (promise)
        release (promise)
        claimed (atom 0)
        scans (atom [])
        opts-seen (atom nil)
        deps {:expand-scope-list identity
              :queue-active? (fn [p s] (and (= sid s)
                                            (= :queued (:status (get @states p)))))
              :scan-in-flight? (constantly false)
              :mark-scheduled! (fn [_] nil)
              :mark-queue-position! (fn [_ _ _ _] nil)
              :claim-queued! (fn [p s]
                               (swap! claimed inc)
                               (state/claim-queued!* states p s (System/currentTimeMillis)))
              :fail-queued! (fn [_ _ _] nil)
              :mark-fanned-out! (fn [_ _ _] nil)
              :verify-carto-backend! (fn [_] nil)
              :await-headroom! (fn [_] (deliver entered true) @release)
              :run-scopes! (fn [p opts]
                             (reset! opts-seen opts)
                             (swap! scans into p))}
        worker (future (run/run-scan-async!* deps [pid] {:queue-claims {pid sid}}))]
    (when (= ::timeout (deref entered 2000 ::timeout))
      (deliver release true)
      (throw (ex-info "Worker did not reach heap admission" {})))
    (let [during (:status (get @states pid))
          cancelled (when cancel?
                      (state/cancel-queued!* states pid sid (System/currentTimeMillis)))]
      (deliver release true)
      (when (= ::timeout (deref worker 2000 ::timeout))
        (future-cancel worker)
        (throw (ex-info "Worker did not leave heap admission" {})))
      {:during during
       :cancelled? (boolean (:cancelled? cancelled))
       :claims @claimed
       :scans @scans
       :heap-admitted? (:heap-admitted? @opts-seen)
       :final (:status (get @states pid))})))

(deftrifecta throttled-scope-remains-cancellable
  hive-carto.cartography.handlers.scan-throttle-claim-test/throttle-before-claim
  {:golden-path "test/golden/cartography/throttled-scope-remains-cancellable.edn"
   :cases {:cancel true :admit false}
   :pred (fn [{:keys [during cancelled? claims scans heap-admitted? final]}]
           (and (= :queued during)
                (if cancelled?
                  (and (= :cancelled final) (= 1 claims) (empty? scans))
                  (and (= :running final) (= 1 claims)
                       (= ["throttled-fixture"] scans) heap-admitted?))))
   :property-type :pred
   :gen (gen/elements [true false])
   :num-tests 30
   :mutations [["claimed-before-admission"
                (fn [result] (assoc result :during :running))]]})

(deftest cancellation-frees-throttled-queue-slot
  (let [result (throttle-before-claim true)]
    (is (= :queued (:during result)))
    (is (= :cancelled (:final result)))
    (is (:cancelled? result))
    (is (= 1 (:claims result)))))
