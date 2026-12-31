;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.carto-editing.patch-apply-operation-facts-test
  "apply-patch! publishes neutral lifecycle facts under one correlation id."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-dsl.result :as r]
            [hive.events.observer :as observer]
            [hive-carto.carto-editing.operation-events :as events]
            [hive-carto.carto-editing.patch :as patch]
            [hive-carto.carto-editing.patch-apply :as sut]))

(def ^:private original
  "(ns operation.fixture)\n\n(defn value [] :before)\n")

(def ^:private observed-events
  #{events/planned-event events/started-event events/stage-event
    events/completed-event events/failed-event events/rolled-back-event})

(def ^:private sink (atom []))

(defn- isolated-observer-registry
  [f]
  (let [before (observer/observers)]
    (try
      (observer/clear-observers!)
      (reset! sink [])
      (observer/register-observer!
       (observer/on-events ::facts observed-events
                           (fn [context]
                             (swap! sink conj (get-in context [:coeffects :event])))))
      (f)
      (finally
        (observer/clear-observers!)
        (run! observer/register-observer! (vals before))))))

(use-fixtures :each isolated-observer-registry)

(defn- temp-source!
  []
  (let [f (java.io.File/createTempFile "operation-facts-" ".clj")]
    (.deleteOnExit f)
    (spit f original)
    (.getAbsolutePath f)))

(defn- replacement
  [file qn]
  (patch/carto-patch
   :patch/replace-form
   {:qn qn
    :file file
    :new-body "(defn value [] :after)"}))

(defn- facts [] @sink)

(defn- event-ids [] (mapv first (facts)))

(defn- payloads [] (mapv second (facts)))

(deftest a-successful-transaction-reports-start-then-completion
  (let [file (temp-source!)
        res (sut/apply-patch! (replacement file "operation.fixture/value")
                              {:command :write-form})]
    (is (r/ok? res))
    (testing "one started fact and one completed fact, in order"
      (is (= [events/started-event events/completed-event] (event-ids))))
    (testing "both facts share a single correlation id"
      (is (= 1 (count (set (map :correlation/id (payloads)))))))
    (let [[started completed] (payloads)]
      (testing "the started fact carries the exact affected files"
        (is (= [file] (:files started)))
        (is (= 1 (:ops-planned started))))
      (testing "the started fact carries a pre-write snapshot digest"
        (let [[ref] (:snapshot-refs started)]
          (is (= file (:path ref)))
          (is (= 64 (count (:sha256 ref))))
          (is (= (count original) (:bytes ref)))))
      (testing "the completed fact reports the applied outcome"
        (is (= :succeeded (:status completed)))
        (is (= [file] (:files completed)))
        (is (= 1 (:ops-executed completed))))
      (testing "attribution names the requested command"
        (is (= "write-form" (:op/command started)))))))

(deftest a-failing-operation-reports-failure-then-rollback
  (let [file (temp-source!)
        res (sut/apply-patch! (replacement file "operation.fixture/missing")
                              {:command :write-form})]
    (is (r/err? res))
    (testing "the failed attempt is retained as evidence after rollback"
      (is (= [events/started-event events/failed-event events/rolled-back-event]
             (event-ids))))
    (let [[started failed rolled-back] (payloads)]
      (is (= 1 (count (set (map :correlation/id [started failed rolled-back])))))
      (is (= :rollback (:error failed)))
      (is (= :failed (get-in failed [:verification :status])))
      (is (true? (:rollback-ok? rolled-back))))
    (testing "the file is restored"
      (is (= original (slurp file))))))

(deftest a-preview-reports-intent-only
  (let [file (temp-source!)
        res (sut/apply-patch! (replacement file "operation.fixture/value")
                              {:preview? true :command :write-form})]
    (is (r/ok? res))
    (is (= [events/planned-event] (event-ids)))
    (let [[planned] (payloads)]
      (is (= :intent (:stage planned)))
      (is (= :planned (:status planned)))
      (is (true? (:preview? planned)))
      (is (= 1 (:ops-planned planned))))
    (testing "nothing was written"
      (is (= original (slurp file))))))

(deftest attribution-is-exact-on-a-dirty-worktree
  (testing "unrelated modified files are never attributed to the transaction"
    (let [patched (temp-source!)
          untouched (temp-source!)
          _ (spit untouched "(ns operation.dirty)\n\n(defn drifted [] :dirty)\n")
          before-dirty (slurp untouched)
          res (sut/apply-patch! (replacement patched "operation.fixture/value")
                                {:command :write-form})]
      (is (r/ok? res))
      (testing "facts name only the patched file"
        (is (= [[patched] [patched]] (mapv :files (payloads))))
        (is (= [[patched] [patched]] (mapv :paths (payloads)))))
      (testing "the snapshot digests only the patched file"
        (is (= [patched] (mapv :path (:snapshot-refs (first (payloads)))))))
      (testing "the drifted file is untouched by the transaction"
        (is (= before-dirty (slurp untouched)))))))

(deftest a-caller-supplied-correlation-id-is-threaded-through
  (let [file (temp-source!)]
    (sut/apply-patch! (replacement file "operation.fixture/value")
                      {:command :write-form
                       :correlation-id "carto-flow-e2e-1"
                       :actor-id "coordinator"})
    (is (= #{"carto-flow-e2e-1"} (set (map :correlation/id (payloads)))))
    (is (= #{"coordinator"} (set (map :actor/id (payloads)))))))

(deftest the-boundary-actor-is-recorded-on-every-fact
  (let [file (temp-source!)]
    (binding [events/*actor-id* "swarm-ling-7"]
      (sut/apply-patch! (replacement file "operation.fixture/value")
                        {:command :write-form}))
    (is (= [events/started-event events/completed-event] (event-ids)))
    (is (= #{"swarm-ling-7"} (set (map :actor/id (payloads)))))))

(deftest an-exploding-observer-cannot-fail-the-transaction
  (let [file (temp-source!)]
    (observer/register-observer!
     (observer/on-events ::boom observed-events
                         (fn [_] (throw (ex-info "observer exploded" {})))))
    (let [res (sut/apply-patch! (replacement file "operation.fixture/value")
                                {:command :write-form})]
      (is (r/ok? res))
      (is (re-find #":after" (slurp file)))
      (is (= [events/started-event events/completed-event] (event-ids))))))