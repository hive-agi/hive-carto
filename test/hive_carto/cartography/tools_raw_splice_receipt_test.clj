;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.tools-raw-splice-receipt-test
  "The raw-splice receipt paths of the public dispatch boundary,
   `tools/handle-codebase-map`, driven through its bound handler port
   (`tools/*handler-of*`): a write that landed at the deadline, a deadline
   with no receipt, and a handler that throws after its journal."
  (:require [clojure.data.json :as json]
            [clojure.test :refer [is]]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-carto.carto-editing.edit-progress :as progress]
            [hive-carto.cartography.tools :as tools]))

(def ^:private real-dispatch tools/handle-codebase-map)

(def ^:private landed
  {:command "raw-splice" :applied? true :journaled? true :commit-id "c1"
   :file "/tmp/receipt.clj" :scope "receipt-test"})

(defn- stub-handler
  "A raw-splice handler for KIND: :landed-at-deadline publishes a journaled
   receipt then blocks; :no-receipt blocks before writing; :throws-after-journal
   publishes then throws. DONE is delivered when the stub returns, so the next
   kind never overlaps a worker still alive past its deadline."
  [kind release done]
  (fn [_params]
    (try
      (case kind
        :landed-at-deadline   (do (some-> progress/*receipt* (reset! landed)) @release)
        :no-receipt           @release
        :throws-after-journal (do (some-> progress/*receipt* (reset! landed))
                                  (throw (ex-info "post-journal step exploded" {}))))
      (finally (deliver done true)))))

(defn- answer-row
  "The decoded answer DISPATCH gives a raw-splice call whose handler is KIND's
   stub, reduced to the fields the receipt decides. Waits for the stub to
   finish before returning."
  [dispatch kind]
  (let [release (promise)
        done    (promise)]
    (try
      (binding [tools/*handler-of* (fn [_] (stub-handler kind release done))]
        (let [payload (json/read-str
                       (:text (dispatch {:command "raw-splice" :file "/tmp/receipt.clj"
                                         :scope "receipt-test" :apply? true
                                         :start-line 1 :start-col 1 :end-line 1
                                         :end-col 1 :new-text "" :timeout-ms 200}))
                       :key-fn keyword)]
          (select-keys payload [:ok? :applied? :write-outcome :reindexed?
                                :reindex-pending :commit-id :reason])))
      (finally
        (deliver release nil)
        (deref done 5000 nil)
        (Thread/sleep 50)))))

(defn- answer-rows [dispatch]
  (into (sorted-map)
        (for [kind [:landed-at-deadline :no-receipt :throws-after-journal]]
          [kind (answer-row dispatch kind)])))

(def ^:private expected-rows
  {:landed-at-deadline   {:ok? true :applied? true :reindexed? false
                          :reindex-pending true :commit-id "c1"}
   :no-receipt           {:ok? false :applied? nil :write-outcome "unknown"
                          :reason "write-outcome-unknown"}
   :throws-after-journal {:ok? true :applied? true :reindexed? false
                          :reindex-pending true :commit-id "c1"}})

(deftrifecta raw-splice-receipt-boundary tools/handle-codebase-map
  {:golden-path "test/golden/hive-carto/raw-splice-receipt-boundary.edn"
   :golden-expr (answer-rows real-dispatch)
   :gen (gen/return {:command "help"})
   :num-tests 3
   :pred (fn [answer] (= "text" (:type answer)))
   :mutations [["drop-the-receipt-binding"
                (fn [params]
                  (binding [progress/*receipt* nil]
                    (let [handler (tools/*handler-of* "raw-splice")]
                      (binding [tools/*handler-of* (fn [_] (fn [p]
                                                             (binding [progress/*receipt* nil]
                                                               (handler p))))]
                        (real-dispatch params)))))]
               ["timeout-as-error"
                (fn [params]
                  (let [answer (real-dispatch params)]
                    (if (= "raw-splice" (:command params))
                      {:type "text"
                       :text (json/write-str {:ok? false :error "raw-splice timed out after 0.2s"})}
                      answer)))]]
   :assert (fn [] (is (= expected-rows (answer-rows tools/handle-codebase-map))))})
