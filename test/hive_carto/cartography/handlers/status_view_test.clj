;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.status-view-test
  "Totality contract + behavioural locks for the carto status-view renderer.
   The property facet is the beaten path: render is total over every
   scan-state shape (nil status, nil started-at, missing result)."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-carto.cartography.handlers.status-view :as sv]))

(def ^:private test-pid "status-view-test/pid")

(defn run-render
  "1-arg entrypoint for deftrifecta: render a scan-state with a fixed pid +
   injected clock so output is deterministic."
  [state]
  (sv/render test-pid state {:now-ms 5000}))

(defn- view-shape-ok?
  "Every render must yield a status map carrying the scope + a string status."
  [v]
  (and (map? v)
       (= test-pid (:scope v))
       (string? (:status v))))

;; ---------------------------------------------------------------------------
;; Generators — span every status, including malformed states
;; ---------------------------------------------------------------------------

(def ^:private gen-status
  (gen/elements [:running :done :scheduled :error :fanned-out :idle nil :bogus]))

(def ^:private gen-nilable-nat
  (gen/one-of [(gen/return nil) gen/nat]))

(def ^:private gen-result
  (gen/one-of [(gen/return nil)
               (gen/hash-map :snippets gen/nat :files gen/nat :edges gen/nat)]))

(def ^:private gen-state
  (gen/let [status  gen-status
            started gen-nilable-nat
            finish  gen-nilable-nat
            result  gen-result
            error   (gen/one-of [(gen/return nil) gen/string-alphanumeric])]
    (cond-> {:status status}
      (some? started) (assoc :started-at started)
      (some? finish)  (assoc :finished-at finish)
      (some? result)  (assoc :result result)
      (some? error)   (assoc :error error))))

;; ---------------------------------------------------------------------------
;; Totality contract — render never throws, always shape-valid
;; ---------------------------------------------------------------------------

(deftrifecta status-view-totality
  hive-carto.cartography.handlers.status-view-test/run-render
  {:gen           gen-state
   :pred          view-shape-ok?
   :property-type :pred
   :num-tests     300})

;; ---------------------------------------------------------------------------
;; Behavioural locks
;; ---------------------------------------------------------------------------

(deftest done-with-nil-started-at-is-total
  (testing "the regression: :done + nil :started-at renders, no NPE"
    (let [v (sv/render test-pid
                       {:status :done :started-at nil :finished-at 200
                        :result {:snippets 225 :files 22 :edges 2322}}
                       {:now-ms 5000})]
      (is (= "done" (:status v)))
      (is (= test-pid (:scope v)))
      (is (not (contains? v :elapsed-ms))
          "elapsed omitted, not fabricated, when started-at unknown")
      (is (= "Scan complete: 225 forms, 22 files, 2322 edges" (:message v))))))

(deftest done-with-started-at-includes-duration
  (testing ":done + known started-at keeps the duration clause"
    (let [v (sv/render test-pid
                       {:status :done :started-at 1000 :finished-at 6000
                        :result {:snippets 5 :files 2 :edges 1}}
                       {:now-ms 9999})]
      (is (= 5000 (:elapsed-ms v)))
      (is (= "Scan complete: 5 forms, 2 files, 1 edges in 5s" (:message v))))))

(deftest nil-status-does-not-throw
  (testing "nil :status renders as \"unknown\" instead of NPE on (name nil)"
    (let [v (sv/render test-pid {:started-at 1000 :finished-at 2000} {:now-ms 5000})]
      (is (= "unknown" (:status v)))
      (is (= 1000 (:elapsed-ms v)))
      (is (not (contains? v :message))))))

(deftest unknown-status-renders-generic
  (testing "an unrecognised status keyword falls through to GenericView"
    (let [v (sv/render test-pid
                       {:status :bogus :started-at 1000 :finished-at 2000}
                       {:now-ms 5000})]
      (is (= "bogus" (:status v)))
      (is (not (contains? v :message))))))

(deftest running-merges-injected-progress
  (testing ":running merges injected progress + derived view"
    (let [v (sv/render test-pid
                       {:status :running :started-at 1000}
                       {:now-ms 4000
                        :progress {:files-seen 3 :files-total 10 :phase :collect}
                        :derived-progress {:progress-pct 30 :message "collect: 3/10"}})]
      (is (= "running" (:status v)))
      (is (= 3000 (:elapsed-ms v)))
      (is (= 3 (:files-seen v)))
      (is (= 10 (:files-total v)))
      (is (= :collect (:phase v)))
      (is (= 30 (:progress-pct v)))
      (is (= "collect: 3/10" (:message v))))))

(deftest error-state-surfaces-error-without-message
  (testing ":error state surfaces :error, no completion message"
    (let [v (sv/render test-pid
                       {:status :error :started-at 1000 :finished-at 1500
                        :error "boom"}
                       {:now-ms 5000})]
      (is (= "error" (:status v)))
      (is (= "boom" (:error v)))
      (is (= 500 (:elapsed-ms v)))
      (is (not (contains? v :message))))))
