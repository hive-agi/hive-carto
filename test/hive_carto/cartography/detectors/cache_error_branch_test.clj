;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.detectors.cache-error-branch-test
  "Locks the CARTO-SMELL fix (kanban 20260712220044): a cache-lookup
   failure downgrades :source to :error but a detector :run-fn throw must
   PROPAGATE — never be swallowed into an empty :ok vector."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-cache.config :as cfg]
            [hive-cache.protocol :as p]
            [hive-carto.cartography.detectors.cache :as cache]
            [hive-carto.cartography.detectors.core :as detectors]))

(def ^:private boom-key ::boom)

(defn- register-boom! []
  (detectors/register! boom-key
                       {:name "boom"
                        :description "always throws"
                        :run-fn (fn [_] (throw (ex-info "kaboom" {:from ::run-fn})))}))

(defn- broken-lookup-cache
  "IHiveCache whose lookup always lands in the :cache-lookup/error branch."
  []
  (reify p/IHiveCache
    (lookup [_ _] {:adt/variant :cache-lookup/error :error "backend down"})
    (store [_ _ _ _] nil)
    (invalidate-key [_ _] nil)
    (invalidate-ns [_ _] nil)
    (stats [_] {:size 0 :hits 0 :misses 0 :evictions 0})))

(deftest error-branch-propagates-run-fn-throw
  (testing "cache-lookup error + throwing detector => ::run-fn-failed ex-info, not {:ok []}"
    (register-boom!)
    (try
      (with-redefs [hive-cache.atom-impl/default-impl (fn [] (broken-lookup-cache))
                    cfg/cache-enabled? (constantly true)
                    cfg/detector-ttl-ms (constantly 1000)]
        (let [ex (try (cache/run-detector-cached boom-key {:scope "x"})
                      nil
                      (catch Exception e e))]
          (is (some? ex) "detector throw must propagate out of the :error branch")
          (is (= :hive-carto.cartography.detectors.core/run-fn-failed
                 (:type (ex-data ex))))))
      (finally
        (detectors/unregister! boom-key)))))

(deftest disabled-branch-propagates-run-fn-throw
  (testing "cache disabled + throwing detector still propagates"
    (register-boom!)
    (try
      (with-redefs [cfg/cache-enabled? (constantly false)]
        (is (thrown? Exception (cache/run-detector-cached boom-key {:scope "x"}))))
      (finally
        (detectors/unregister! boom-key)))))
