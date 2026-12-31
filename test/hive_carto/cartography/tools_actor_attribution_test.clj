;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.tools-actor-attribution-test
  "The carto tool boundary resolves the calling agent and binds it as
   `operation-events/*actor-id*` for the handler call.

   Covered:
     A1 caller-actor-id reads :agent-id, then the agent part of :-caller-id
     A2 handle-codebase-map binds the resolved actor around the handler
     A3 a nested dispatch with no identity keeps the enclosing actor
     A4 a call with no identity binds nil, so facts fall back to \"carto\""
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.carto-editing.operation-events :as events]
            [hive-carto.cartography.handlers.common :as common]
            [hive-carto.cartography.tools :as tools]))

(deftest caller-actor-id-resolves-the-calling-agent
  (testing "the injected caller id yields its agent part, session suffix dropped"
    (is (= "swarm-ling-7" (common/caller-actor-id {:-caller-id "swarm-ling-7:12345"})))
    (is (= "swarm-ling-7" (common/caller-actor-id {:_caller_id "swarm-ling-7:12345"}))))
  (testing "the coordinator's caller id names the coordinator"
    (is (= "coordinator" (common/caller-actor-id {:-caller-id "coordinator:9876"}))))
  (testing "a non-blank agent id wins, trimmed"
    (is (= "ling-x" (common/caller-actor-id {:agent-id " ling-x "
                                             :-caller-id "coordinator:1"}))))
  (testing "blank or non-string identity values are ignored"
    (is (= "ling-y" (common/caller-actor-id {:agent-id "  " :-caller-id "ling-y:42"})))
    (is (nil? (common/caller-actor-id {:agent-id 7})))
    (is (nil? (common/caller-actor-id {})))))

(defn- actor-seen-by-handler
  "The `*actor-id*` value a handler call observes when dispatched with `params`."
  [params]
  (let [seen (promise)]
    (with-redefs-fn {#'tools/invoke-with-timeout
                     (fn [_canonical _handler _params _timeout-ms]
                       (deliver seen events/*actor-id*)
                       {:type "text" :text "stub"})}
      #(tools/handle-codebase-map (merge {:command "read-form"
                                          :qn "a.b/c"
                                          :scope "hive-carto"}
                                         params)))
    (deref seen 1000 ::not-dispatched)))

(deftest the-boundary-binds-the-calling-agent
  (testing "A2 the injected caller id is bound for the handler"
    (is (= "swarm-ling-7" (actor-seen-by-handler {:_caller_id "swarm-ling-7:12345"}))))
  (testing "A3 a nested dispatch without identity keeps the enclosing actor"
    (is (= "outer-ling"
           (binding [events/*actor-id* "outer-ling"]
             (actor-seen-by-handler {})))))
  (testing "A4 no identity anywhere binds nil"
    (is (nil? (actor-seen-by-handler {})))))
