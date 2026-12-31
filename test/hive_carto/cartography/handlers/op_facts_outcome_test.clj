(ns hive-carto.cartography.handlers.op-facts-outcome-test
  "with-operation-facts closes a raw-splice bracket by its write receipt: a
   landed, journaled write completes (indexed or not); a landed write with no
   journal fails, naming that; a refusal fails; a preview only plans. Facts
   are read through the observer registry, never by redefining the emitter."
  (:require [clojure.test :refer [deftest is use-fixtures]]
            [clojure.test.check.generators :as gen]
            [hive-dsl.result :as r]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-carto.carto-editing.operation-events :as ops]
            [hive-carto.cartography.handlers.common :as common]
            [hive-carto.cartography.handlers.op-facts :as facts]
            [hive-carto.cartography.test-support.fact-sink :as fact-sink]))

(use-fixtures :each fact-sink/with-fact-sink)

(defn- answering
  "A handler body answering PAYLOAD as its MCP text result."
  [payload]
  (fn [] (common/text-result payload)))

(defn- timeline
  "What a bracket returned, reduced to what landed, beside the facts the
   observers saw while it ran. Drains the sink."
  [result]
  {:answer (select-keys (common/result-payload result) [:ok? :applied?])
   :facts  (fact-sink/drain!)})

(def ^:private raw-splice {:command "raw-splice" :scope "acme"})

(deftrifecta bracketed-edit-outcome facts/with-operation-facts
  {:golden-path "test/golden/hive-carto/bracketed-edit-outcome.edn"
   :apply? true
   :xf timeline
   :cases {:landed-indexed
           [raw-splice (answering {:ok? true :applied? true :journaled? true
                                   :reindexed? true})]
           :landed-not-indexed
           [raw-splice (answering {:ok? true :applied? true :journaled? true
                                   :reindexed? false :reindex-pending true})]
           :landed-unjournaled
           [raw-splice (answering {:ok? false :applied? true :journaled? false
                                   :write-outcome "applied-unjournaled"
                                   :error "Raw splice could not be journaled and rollback failed; check the file before retrying"})]
           :refused
           [raw-splice (answering {:ok? false :applied? false
                                   :error "carto write refused: f changed since the splice was planned. Re-read it and plan again."})]
           :preview
           [(assoc raw-splice :preview? true) (answering {:ok? true :applied? false})]}
   :gen (gen/let [preview?   gen/boolean
                  applied?   (gen/elements [true false nil])
                  journaled? (gen/elements [true false nil])
                  reindexed? gen/boolean
                  error      (gen/one-of [(gen/return nil) gen/string-alphanumeric])]
          [(assoc raw-splice :preview? preview?)
           (answering (cond-> {:ok? (boolean (and applied? journaled?))
                               :applied? applied? :journaled? journaled?
                               :reindexed? reindexed?}
                        error (assoc :error error)))])
   :num-tests 50
   ;; Every bracket closes exactly once, and by its write receipt: a landed,
   ;; journaled write never closes as a failure; a landed, unjournaled one
   ;; never closes as a success.
   :pred (fn [result]
           (let [payload (common/result-payload result)
                 events  (mapv first (fact-sink/drain!))
                 closing (remove #{ops/started-event} events)]
             (or (= [ops/planned-event] events)
                 (and (= ops/started-event (first events))
                      (= 1 (count closing))
                      (case [(true? (:applied? payload)) (true? (:journaled? payload))]
                        [true true]  (= [ops/completed-event] closing)
                        [true false] (= [ops/failed-event] closing)
                        true)))))
   :mutations [["silent-bracket" (fn [_ body-fn] (body-fn))]
               ["drop-response" (fn [_ _] nil)]
               ["landed-is-enough"
                ;; The round-1 classification: applied? alone decides, so a
                ;; write with no journal completes.
                (fn [params body-fn]
                  (let [context (ops/operation-context params)
                        _       (ops/emit! [(ops/started-fact context {})])
                        result  (body-fn)
                        payload (common/result-payload result)]
                    (ops/emit! (ops/terminal-facts
                                context
                                (if (true? (:applied? payload))
                                  (r/ok {:files-changed [] :ops-executed 1})
                                  (r/err "refused" {}))))
                    result))]]})

(deftest landed-but-not-indexed-emits-completed-not-failure
  (facts/with-operation-facts
   raw-splice
   (answering {:ok? true :applied? true :journaled? true
               :reindexed? false :reindex-pending true}))
  (let [seen (fact-sink/drain!)]
    (is (some #(= ops/completed-event (first %)) seen))
    (is (not-any? #(= ops/failed-event (first %)) seen))
    (is (some #(= "raw-splice applied, not indexed" (second %)) seen))))
