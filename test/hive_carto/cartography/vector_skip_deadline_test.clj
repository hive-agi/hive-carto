;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.vector-skip-deadline-test
  "The whole path, with nothing stubbed between the store and the answer: a
   :carto store that stops answering makes the facade throw
   :carto/vector-store-unresponsive on its deadline, and a multi-search that
   ran its semantic leg through the real semantic-grep must SAY the vector
   leg was skipped and why (an earlier bug report, item 2).

   vector-skip-trifecta-test pins the marker over injected failures. This
   suite pins that the facade's real deadline failure reaches it with its
   category intact. The deadline is bound to 200ms, as in
   vectordb-deadline-test."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.multi-search :as ms]
            [hive-carto.cartography.semantic-grep :as sg]
            [hive-carto.cartography.vectordb-deadline :as deadline]
            [hive-carto.runtime.ports :as ports]
            [hive-dsl.result :as r]
            [hive-spi.memory.ports :as memory]))

(defn- store
  "A store whose semantic search runs SEARCH. Every other read answers empty."
  [search]
  (reify
    memory/IMemoryStore
    (connect! [_ _] true)
    (disconnect! [_] true)
    (connected? [_] true)
    (health-check [_] {:ok true})
    (add-entry! [_ entry] (:id entry))
    (get-entry [_ _id] nil)
    (update-entry! [_ _id _updates] nil)
    (delete-entry! [_ _id] nil)
    (query-entries [_ _opts] [])
    (search-similar [_ _query _opts] (search))
    (supports-semantic-search? [_] true)
    (cleanup-expired! [_] {:count 0 :deleted-ids []})
    (entries-expiring-soon [_ _days _opts] [])
    (find-duplicate [_ _type _hash _opts] nil)
    (store-status [_] {:status :ok})
    (reset-store! [_] nil)))

(def ^:private collectors
  "Tag leg answers one row; the semantic leg is the REAL semantic-grep."
  {:tag-fn        (fn [_] [{:qn "foo/bar" :ns "foo" :name "bar" :scope "s1"}])
   :semantic-fn   sg/semantic-grep
   :structural-fn (fn [_] [])
   :scope->dir-fn (fn [_] nil)
   :kg-rank-fn    (fn [_] {:qn->caller-cnt {}})})

(defn- search-with
  "Run THUNK-OF-STORE-SEARCH as the store's semantic search under a 200ms
   search deadline, and answer what F returns."
  [search f]
  (ports/with-ports {:memory/store (fn [_slot] (store search))}
    (binding [deadline/*search-deadline-ms* 200]
      (f))))

(defn- multi []
  (ms/multi-search {:scopes ["s1"] :query "bar" :ns-pattern "foo"
                    :modes ["tag" "semantic"]}
                   collectors))

(deftest a-stalled-store-is-announced-as-a-skipped-vector-leg
  (let [release (promise)]
    (try
      (let [started (System/currentTimeMillis)
            out     (search-with #(deref release 60000 []) multi)
            elapsed (- (System/currentTimeMillis) started)]
        (testing "the answer still carries the legs that worked"
          (is (= 1 (:count out)))
          (is (= ["foo/bar"] (mapv :qn (:results out)))))
        (testing "and says the vector leg contributed nothing"
          (is (true? (:vector-skipped? out)))
          (is (= ["s1"] (mapv :scope (:vector-skip-reasons out))))
          (is (= {:semantic :errored} (:degraded out))))
        (testing "naming the deadline, not a generic backend failure"
          (let [reason (-> out :vector-skip-reasons first :reason)]
            (is (str/includes? reason ":carto/vector-store-unresponsive") reason)
            (is (str/includes? reason "200ms") reason)))
        (is (< elapsed 10000) (str "answered in " elapsed "ms")))
      (finally (deliver release :done)))))

(deftest semantic-grep-keeps-the-deadline-category
  (let [release (promise)]
    (try
      (let [res (search-with #(deref release 60000 [])
                             #(sg/semantic-grep {:query "bar" :scope "s1"}))]
        (is (r/err? res))
        (is (= :carto/vector-store-unresponsive (:error res)))
        (is (true? (:vector-skipped? res))))
      (finally (deliver release :done)))))

(deftest a-throwing-store-is-announced-too
  (let [out (search-with #(throw (ex-info "boom" {:error :store/broken})) multi)]
    (is (true? (:vector-skipped? out)))
    (is (str/includes? (-> out :vector-skip-reasons first :reason) ":store/broken"))
    (is (= 1 (:count out)))))

(deftest an-answering-store-is-not-marked
  (let [out (search-with (fn [] []) multi)]
    (is (not (contains? out :vector-skipped?)))
    (is (not (contains? out :vector-partial?)))
    (is (not (contains? out :vector-skip-reasons)))
    (is (= [] (:errors out)))))
