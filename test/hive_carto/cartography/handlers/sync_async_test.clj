;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.sync-async-test
  "`sync` with :async true dispatches like `scan` does: the scope is stamped
   :running before the call returns, the work runs on the submitted thread,
   and finalize-scope! records the outcome for `status`.

   an earlier bug report: a synchronous sync of a handful of stale
   files exceeded the 120 s call bound and had no pollable shape."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.data.json :as json]
            [hive-carto.cartography.handlers.sync :as sync]))

(defn- parse [r]
  (json/read-str (:text r) :key-fn keyword))

(defn- recording-deps
  "Sync deps whose lifecycle seams record into `calls`, with the submitted
   thunk run inline so the outcome is observable without a thread."
  [calls & {:keys [in-flight? sync!]}]
  {:seed-running!            (fn [pid] (swap! calls conj [:seed pid]))
   :finalize-scope!          (fn [pid outcome] (swap! calls conj [:finalize pid outcome]))
   :scan-in-flight?          (or in-flight? (constantly false))
   :submit!                  (fn [thunk] (swap! calls conj [:submit]) (thunk))
   :sync!                    (or sync! (fn [_ _] {:route :no-changes :changed 0
                                                  :message "up to date"}))
   :emit-fin                 (fn [pid state] (swap! calls conj [:emit pid state]))
   :reconcile-changed-files! (fn [& _] nil)})

(deftest an-async-sync-seeds-running-then-finalizes-with-the-route-map
  (let [calls (atom [])
        r     (sync/dispatch-sync-async!* (recording-deps calls) {:scope "test"})]
    (testing "the answer is the dispatch, not the outcome"
      (is (= "sync" (:command r)))
      (is (= "started" (:status r)))
      (is (true? (:async r)))
      (is (= "test" (:scope r)))
      (is (re-find #"command='status'" (:message r))))
    (testing "seed precedes submit, and the route map is the finalized result"
      (is (= [[:seed "test"] [:submit]
              [:finalize "test" {:result {:route :no-changes :changed 0
                                          :message "up to date"}}]]
             @calls)))))

(deftest an-async-sync-silences-the-sync-emit-so-finalize-emits-once
  (let [calls (atom [])
        seen  (atom nil)
        deps  (recording-deps calls
                              :sync! (fn [deps _]
                                       ((:emit-fin deps) "test" {:status :done})
                                       (reset! seen :ran)
                                       {:route :incremental :synced-files 2}))]
    (sync/dispatch-sync-async!* deps {:scope "test"})
    (is (= :ran @seen))
    (is (not-any? #(= :emit (first %)) @calls)
        "the sync's own emit must not fire; finalize-scope! owns the event")))

(deftest a-failing-async-sync-finalizes-with-the-error
  (let [calls (atom [])
        deps  (recording-deps calls :sync! (fn [_ _] (throw (ex-info "kondo died" {}))))]
    (sync/dispatch-sync-async!* deps {:scope "test"})
    (is (= [:finalize "test" {:error "kondo died"}] (last @calls)))))

(deftest a-scope-already-in-flight-is-answered-running-and-not-dispatched
  (let [calls (atom [])
        r     (sync/dispatch-sync-async!* (recording-deps calls :in-flight? (constantly true))
                                          {:scope "test"})]
    (is (= "running" (:status r)))
    (is (= "test" (:scope r)))
    (is (empty? @calls))))

(deftest handle-sync-routes-on-the-async-param-and-stays-synchronous-without-it
  (let [calls (atom [])
        deps  (recording-deps calls)]
    (testing "background true answers started through the wire envelope"
      (let [r (parse (sync/handle-sync* deps {:scope "test" :background true}))]
        (is (= "started" (:status r)))
        (is (= [:seed "test"] (first @calls)))))
    (testing "the async? alias counts too; a bare async is the host's key, not ours"
      (reset! calls [])
      (is (= "started" (:status (parse (sync/handle-sync* deps {:scope "test" :async? true})))))
      (reset! calls [])
      (is (= "started" (:status (parse (sync/handle-sync* deps {:scope "test" :async true}))))))
    (testing "without it the sync runs inline and answers its route"
      (reset! calls [])
      (let [r (parse (sync/handle-sync* deps {:scope "test"}))]
        (is (= 0 (:changed r)))
        (is (= "up to date" (:message r)))
        (is (empty? @calls) "no lifecycle seam is touched on the synchronous path")))))
