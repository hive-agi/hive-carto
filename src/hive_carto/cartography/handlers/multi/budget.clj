;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.multi.budget
  "Per-op time budgets inside one `multi` batch.

   Contract: the batch has a deadline (its own call bound, or none). Each op
   runs with :timeout-ms = min(its own budget, time left before the deadline
   minus a margin). An op that would get no time is not dispatched and becomes
   a failed row, so a batch returns the rows it finished instead of timing out
   as a whole."
  (:require [malli.core :as m]))

(defn op-budget-ms
  "Pure. The :timeout-ms one op runs with.

   requested-ms  the op's own budget, nil = unbounded
   remaining-ms  time left before the batch deadline, nil = no deadline
   margin-ms     kept back so the batch can still answer

   -> a positive ms, nil (unbounded op in an unbounded batch), or :exhausted
      when the batch has no time left for it."
  [{:keys [requested-ms remaining-ms margin-ms]}]
  (if (nil? remaining-ms)
    requested-ms
    (let [left (- (long remaining-ms) (long (or margin-ms 0)))]
      (cond
        (<= left 0)          :exhausted
        (nil? requested-ms)  left
        :else                (min (long requested-ms) left)))))

(defn budgeted-dispatch
  "Wrap `dispatch` (params -> response) so each call runs under
   `op-budget-ms`.

   deps: {:dispatch :now-ms (-> ms) :deadline-ms (ms | nil) :margin-ms
          :requested-ms (params -> ms | nil) :exhausted (params -> response)}"
  [{:keys [dispatch now-ms deadline-ms margin-ms requested-ms exhausted]}]
  (fn [params]
    (let [b (op-budget-ms {:requested-ms (requested-ms params)
                           :remaining-ms (when deadline-ms (- (long deadline-ms) (long (now-ms))))
                           :margin-ms    margin-ms})]
      (cond
        (= :exhausted b) (exhausted params)
        (nil? b)         (dispatch params)
        :else            (dispatch (-> params (dissoc :timeout) (assoc :timeout-ms b)))))))

(m/=> op-budget-ms
      [:=> [:cat [:map
                  [:requested-ms {:optional true} [:maybe :int]]
                  [:remaining-ms {:optional true} [:maybe :int]]
                  [:margin-ms {:optional true} [:maybe :int]]]]
       [:or [:= :exhausted] [:maybe pos-int?]]])
