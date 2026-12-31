;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.handlers.refs-source-default-test
  "`carto refs` answers from stored edges unless live analysis is asked for,
   and live analysis runs behind a bounded bulkhead that fails loud."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.carto-editing.kondo-cache :as kc]
            [hive-carto.cartography.handlers.refs :as handler]))

(defn- handler-var [sym]
  (or (ns-resolve 'hive-carto.cartography.handlers.refs sym)
      (throw (ex-info "handler var missing" {:sym sym}))))

(def ^:private stored-report
  {:target {:ns "target.ns" :name "target"} :references [] :definitions []})

(defn- run-refs [params calls]
  (with-redefs-fn {(handler-var 'collect-paths) (constantly {:paths ["/fixture/src"]
                                                             :scopes ["fixture"]})
                   (handler-var 'live-report)   (fn [& _] (swap! calls conj :live)
                                                  {:report stored-report})
                   (handler-var 'kg-report)     (fn [& _] (swap! calls conj :kg)
                                                  {:report stored-report})
                   (handler-var 'text-result)   identity}
    #(handler/handle-carto-refs (merge {:qn "target.ns/target" :scope "fixture"
                                        :context false}
                                       params))))

(deftest default-source-is-stored-edges
  (testing "no :source reads the KG and never runs clj-kondo"
    (let [calls (atom [])
          r     (run-refs {} calls)]
      (is (= :kg (:source r)))
      (is (= [:kg] @calls))))
  (testing ":source live stays an explicit opt-in"
    (let [calls (atom [])
          r     (run-refs {:source "live"} calls)]
      (is (= :live (:source r)))
      (is (= [:live] @calls))))
  (testing ":source both still runs both legs"
    (let [calls (atom [])]
      (run-refs {:source "both"} calls)
      (is (= #{:live :kg} (set @calls))))))

(deftest live-analysis-is-bounded-by-a-bulkhead
  (let [permits  @(handler-var 'live-permits)
        entered  (java.util.concurrent.CountDownLatch. permits)
        release  (java.util.concurrent.CountDownLatch. 1)
        analyses (atom 0)]
    (with-redefs [kc/analyze (fn [_]
                               (swap! analyses inc)
                               (.countDown entered)
                               (.await release 10 java.util.concurrent.TimeUnit/SECONDS)
                               {:var-usages [] :var-definitions []
                                :namespace-usages [] :namespace-definitions []})]
      (with-redefs-fn {(handler-var 'live-acquire-timeout-ms) 150}
        (fn []
          (let [holders (doall (for [_ (range permits)]
                                 (future (#'handler/live-report ["/fixture/src"] "a.b/c"))))]
            (try
              (is (.await entered 5 java.util.concurrent.TimeUnit/SECONDS)
                  "every permit is taken by a blocked analysis")
              (let [t0       (System/nanoTime)
                    {:keys [error]} (#'handler/live-report ["/fixture/src"] "a.b/c")
                    waited   (/ (- (System/nanoTime) t0) 1e6)]
                (testing "the call past the permit count fails instead of queueing"
                  (is (string? error))
                  (is (str/includes? error "retry"))
                  (is (= permits @analyses) "the rejected call never started an analysis")
                  (is (< waited 3000) "rejection is bounded by the acquire timeout")))
              (finally
                (.countDown release)
                (run! deref holders))))
          (testing "permits are returned once the holders finish"
            (is (contains? (#'handler/live-report ["/fixture/src"] "a.b/c") :report))))))))
