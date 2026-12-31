;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.test-support.fact-sink
  "Observe the `:carto/operation-*` facts a test's edits emit, through the
   hive-events observer registry: the port `operation-events/emit!` delivers
   to. No redefinition of the emitter; the registry the fixture replaced is
   restored afterwards."
  (:require [hive.events.observer :as observer]
            [hive-carto.carto-editing.operation-events :as ops]))

(def ^:private operation-events
  #{ops/planned-event ops/started-event ops/stage-event
    ops/completed-event ops/failed-event ops/rolled-back-event})

(def ^:private seen
  "Facts the sink received since the last drain, oldest first."
  (atom []))

(defn with-fact-sink
  "Fixture: for the test's duration the observer registry holds only a sink
   collecting every operation fact; the registry it replaced is restored."
  [test-fn]
  (let [before (observer/observers)]
    (try
      (observer/clear-observers!)
      (reset! seen [])
      (observer/register-observer!
       (observer/on-events ::sink operation-events
                           (fn [context]
                             (swap! seen conj (get-in context [:coeffects :event])))))
      (test-fn)
      (finally
        (observer/clear-observers!)
        (reset! seen [])
        (run! observer/register-observer! (vals before))))))

(defn drain!
  "The facts seen since the last drain, as [event-id summary
   verification-status] triples a timeline reader acts on; empties the sink."
  []
  (let [[facts _] (reset-vals! seen [])]
    (mapv (fn [[event-id fact]]
            [event-id (:summary fact) (get-in fact [:verification :status])])
          facts)))
