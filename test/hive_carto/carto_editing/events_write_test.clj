;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.events-write-test
  "The :file/write handler performs the write and answers the MCP response.
   Propagation is the carto-propagate :after interceptor's job: the handler
   emits no events of its own, and a :changed-forms coeffect is not a seam.

   an earlier bug report: the handler once built its own event list
   (including :carto/re-scan) gated on a :changed-forms coeffect nothing set,
   so that list was dead and the docstring promised events that never fired."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.carto-editing.events :as events]))

(def ^:private path "/tmp/acme/src/acme/y.clj")

(defn- run-write
  "Drive handle-file-write with the disk write stubbed. Returns
   {:result <effects map> :written <path handed to perform-write!, or nil>}."
  [coeffects]
  (let [written (atom nil)]
    (with-redefs-fn {#'events/perform-write!
                     (fn [_cofx params]
                       (reset! written (:path params))
                       (:path params))}
      (fn []
        {:result  (events/handle-file-write
                   coeffects
                   [:file/write {:path path :content "(ns acme.y)"}])
         :written @written}))))

(deftest the-write-handler-writes-and-emits-no-events
  (let [{:keys [result written]} (run-write {})]
    (testing "the write happens inside the handler, before any :after phase"
      (is (= path written)))
    (testing "the MCP response carries the path"
      (is (= path (get-in result [:mcp-response :path]))))
    (testing "propagation belongs to carto-propagate :after, not the handler"
      (is (not (contains? result :dispatch-n))))))

(deftest a-changed-forms-coeffect-is-not-a-seam
  (let [{:keys [result]} (run-write {:changed-forms     [{:name "f"}]
                                     :signature-changes {"acme.y/f" {}}})]
    (is (not (contains? result :dispatch-n))
        "no interceptor injects these; the handler must not read them")))

(deftest a-conflict-skips-the-write-and-surfaces-the-payload
  (let [conflict {:expected-hash "a" :actual-hash "b"}
        {:keys [result written]} (run-write {:carto-conflict? true
                                             :carto-conflict  conflict})]
    (is (nil? written) "nothing touches disk on a conflict")
    (is (= conflict (:mcp-response result)))
    (is (= conflict (:carto-conflict result)))
    (is (not (contains? result :dispatch-n)))))
