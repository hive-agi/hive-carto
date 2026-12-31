;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.detectors.cache-key-sharing-test
  "The detector cache key is the detector's declared footprint, not the whole
   request: calls that differ only in post-run filtering share one entry, a
   scheduler pre-warm serves the next MCP call, and a run is marked partial
   only by errors recorded inside that run."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-cache.config :as cfg]
            [hive-carto.carto-editing.errors :as cerr]
            [hive-carto.cartography.detectors.cache :as dcache]
            [hive-carto.cartography.detectors.core :as detectors]
            [hive-carto.cartography.detectors.scheduler :as scheduler]
            [hive-carto.cartography.handlers.common :as common]
            [hive-carto.cartography.handlers.detectors :as handler]))

(def ^:private counted-key ::counted)
(def ^:private runs (atom 0))

(defn- register-counted! []
  (detectors/register! counted-key
                       {:name        "counted"
                        :description "counts its runs"
                        :run-fn      (fn [_]
                                       (swap! runs inc)
                                       [{:qn "t/a" :file "/t.clj" :line 1 :reason "r" :confidence 0.9}
                                        {:qn "t/b" :file "/t.clj" :line 2 :reason "r" :confidence 0.4}])
                        :footprint   {:params-keys #{:scope}}}))

(use-fixtures :each
  (fn [run]
    (reset! runs 0)
    (register-counted!)
    (try
      (with-redefs [cfg/cache-enabled?   (constantly true)
                    cfg/detector-ttl-ms  (constantly 60000)
                    common/text-result   identity]
        (run))
      (finally
        (detectors/unregister! counted-key)))))

(defn- fresh-scope [label] (str label "-" (System/nanoTime)))

(deftest post-run-params-share-one-entry
  (let [scope (fresh-scope "limit-share")]
    (testing "a second call differing only in :limit and :min-confidence is a hit"
      (is (= :miss (:source (dcache/run-detector-cached counted-key
                                                        {:scope scope :limit 5 :min-confidence 0.0}))))
      (is (= :hit (:source (dcache/run-detector-cached counted-key
                                                       {:scope scope :limit 50 :min-confidence 0.5}))))
      (is (= 1 @runs)))
    (testing "the handler still applies each caller's own :limit and :min-confidence"
      (let [r (handler/handle-carto-detect {:detector counted-key :scope scope
                                            :limit 1 :min-confidence 0.5})]
        (is (= :hit (get-in r [:cache :source])))
        (is (= ["t/a"] (mapv :qn (:results r))))
        (is (= 1 @runs))))
    (testing "a footprint key still separates entries"
      (is (= :miss (:source (dcache/run-detector-cached counted-key {:scope (str scope "-other")}))))
      (is (= 2 @runs)))))

(deftest undeclared-footprint-keeps-detector-specific-params-in-the-key
  (let [k     ::undeclared
        scope (fresh-scope "undeclared")]
    (detectors/register! k {:run-fn (fn [{:keys [days]}]
                                      [{:qn (str "t/" days) :file "/t.clj" :line 1
                                        :reason "r" :confidence 1.0}])})
    (try
      (is (= :miss (:source (dcache/run-detector-cached k {:scope scope :days 7 :limit 5}))))
      (is (= :hit (:source (dcache/run-detector-cached k {:scope scope :days 7 :limit 9}))))
      (is (= :miss (:source (dcache/run-detector-cached k {:scope scope :days 30 :limit 5}))))
      (finally (detectors/unregister! k)))))

(deftest scheduler-prewarm-serves-the-handler
  (let [scope (fresh-scope "prewarm")]
    (#'scheduler/sweep-detector! :cheap counted-key scope)
    (is (= 1 @runs) "the sweep computed once")
    (let [r (handler/handle-carto-detect {:detector counted-key :scope scope
                                          :limit 50 :min-confidence 0.0})]
      (is (= :hit (get-in r [:cache :source])) "the MCP call reads the pre-warmed entry")
      (is (= 2 (:count r)))
      (is (= 1 @runs)))))

(deftest another-runs-error-does-not-mark-this-run-partial
  (let [victim-k   ::victim
        failing-k  ::failing
        in-victim  (java.util.concurrent.CountDownLatch. 1)
        recorded   (java.util.concurrent.CountDownLatch. 1)
        row        {:qn "t/v" :file "/t.clj" :line 1 :reason "r" :confidence 1.0}]
    (detectors/register! victim-k {:run-fn (fn [_]
                                             (.countDown in-victim)
                                             (.await recorded 5 java.util.concurrent.TimeUnit/SECONDS)
                                             [row])
                                   :footprint {:params-keys #{:scope}}})
    (detectors/register! failing-k {:run-fn (fn [_]
                                              (.await in-victim 5 java.util.concurrent.TimeUnit/SECONDS)
                                              (cerr/record-result!
                                               ::budgeted-stage
                                               (cerr/carto-err :carto/budget-exhausted {:stage ::budgeted-stage}))
                                              (.countDown recorded)
                                              [row])
                                    :footprint {:params-keys #{:scope}}})
    (try
      (let [victim  (future (dcache/run-detector-cached victim-k {:scope (fresh-scope "victim")}))
            failing (future (dcache/run-detector-cached failing-k {:scope (fresh-scope "failing")}))]
        (testing "the run that recorded the truncation is partial"
          (is (true? (:partial @failing))))
        (testing "the concurrent run that recorded nothing is complete"
          (is (false? (:partial @victim)))))
      (testing "the disabled path captures per run as well"
        (with-redefs [cfg/cache-enabled? (constantly false)]
          (let [in2   (java.util.concurrent.CountDownLatch. 1)
                rec2  (java.util.concurrent.CountDownLatch. 1)]
            (detectors/register! victim-k {:run-fn (fn [_] (.countDown in2)
                                                     (.await rec2 5 java.util.concurrent.TimeUnit/SECONDS)
                                                     [row])})
            (detectors/register! failing-k {:run-fn (fn [_] (.await in2 5 java.util.concurrent.TimeUnit/SECONDS)
                                                      (cerr/record-result!
                                                       ::budgeted-stage
                                                       (cerr/carto-err :carto/budget-exhausted {:stage ::budgeted-stage}))
                                                      (.countDown rec2)
                                                      [row])})
            (let [victim  (future (dcache/run-detector-cached victim-k {:scope "v"}))
                  failing (future (dcache/run-detector-cached failing-k {:scope "f"}))]
              (is (true? (:partial @failing)))
              (is (false? (:partial @victim)))))))
      (finally
        (detectors/unregister! victim-k)
        (detectors/unregister! failing-k)))))
