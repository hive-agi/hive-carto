;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.mutation-runner-test
  (:require [clojure.test :refer [deftest is]]
            [hive-carto.cartography.mutation-runner :as runner]))

(defn- ok-sync
  [calls]
  (fn [params]
    (swap! calls conj params)
    {:type "text" :text "{}"}))

(deftest mutation-runner-preflights-applies-post-syncs-and-emits-events
  (let [sync-calls (atom [])
        events     (atom [])
        result     (runner/run-mutation!
                    {:operation :move-namespace
                     :scope "scope-x"
                     :preview? false
                     :sync-fn (ok-sync sync-calls)
                     :dispatch! #(swap! events conj %)
                     :execute! (fn []
                                 {:ok {:changed-files ["/tmp/a.clj"]
                                       :value 42}})})]
    (is (= {:ok {:changed-files ["/tmp/a.clj"]
                 :value 42
                 :sync {:preflight true :post-write true}}}
           result))
    (is (= [{:scope "scope-x"}
            {:scope "scope-x" :paths ["/tmp/a.clj"]}]
           @sync-calls))
    (is (= [:carto.mutation/preflight-sync
            :carto.mutation/apply
            :carto.mutation/post-sync
            :carto.mutation/succeeded]
           (mapv (comp :stage second) @events)))))

(deftest mutation-runner-skips-post-sync-on-preview
  (let [sync-calls (atom [])
        result     (runner/run-mutation!
                    {:operation :move-namespace
                     :scope "scope-x"
                     :preview? true
                     :sync-fn (ok-sync sync-calls)
                     :dispatch! (constantly nil)
                     :execute! (fn []
                                 {:ok {:changed-files ["/tmp/a.clj"]}})})]
    (is (= {:preflight true :post-write false}
           (-> result :ok :sync)))
    (is (= [{:scope "scope-x"}] @sync-calls))))

(deftest mutation-runner-stops-on-preflight-error
  (let [executed? (atom false)
        events    (atom [])
        result    (runner/run-mutation!
                   {:operation :move-namespace
                    :scope "scope-x"
                    :sync-fn (fn [_]
                               {:type "text" :text "{\"error\":\"boom\"}"})
                    :dispatch! #(swap! events conj %)
                    :execute! (fn []
                                (reset! executed? true)
                                {:ok {}})})]
    (is (= false @executed?))
    (is (= :carto.mutation/preflight-sync (:stage result)))
    (is (:error result))
    (is (= [:carto.mutation/preflight-sync
            :carto.mutation/failed]
           (mapv (comp :stage second) @events)))))

(deftest mutation-runner-uses-protocol-ports
  (let [sync-calls (atom [])
        events     (atom [])
        operation  (reify runner/ICartoMutationOperation
                     (execute-op! [_]
                       {:ok {:changed-files ["/ignored.clj"]
                             :value 7}})
                     (changed-paths [_ _result]
                       ["/custom.clj"]))
        sync-port  (reify runner/ICartoMutationSync
                     (sync! [_ request]
                       (swap! sync-calls conj request)
                       {:type "text" :text "{}"})
                     (sync-error [_ _response]
                       nil))
        event-sink (reify runner/IMutationEventSink
                     (publish! [_ event]
                       (swap! events conj event)
                       nil))
        policy     (reify runner/IMutationSyncPolicy
                     (post-sync-paths [_ context result]
                       (is (= :custom-op (:operation context)))
                       (is (= 7 (-> result :ok :value)))
                       (runner/changed-paths operation result)))
        result     (runner/run-mutation!
                    {:operation :custom-op
                     :scope "scope-x"
                     :sync-port sync-port
                     :event-sink event-sink
                     :operation-port operation
                     :sync-policy policy})]
    (is (= {:ok {:changed-files ["/ignored.clj"]
                 :value 7
                 :sync {:preflight true :post-write true}}}
           result))
    (is (= [{:scope "scope-x"}
            {:scope "scope-x" :paths ["/custom.clj"]}]
           @sync-calls))
    (is (= [:carto.mutation/preflight-sync
            :carto.mutation/apply
            :carto.mutation/post-sync
            :carto.mutation/succeeded]
           (mapv (comp :stage second) @events)))))