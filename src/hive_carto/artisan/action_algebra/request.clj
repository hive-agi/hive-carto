;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.request
  "Constructor of an `action_plan` request map: verb, qn, optional scope and
   the verb's own fields."
  (:require [malli.core :as m]))

(def command
  "The tool command every action-plan request addresses."
  "action_plan")

(defn action-plan-request
  "An action_plan request for `verb` on `qn`, carrying `fields` (the verb's own
   keys). `:scope` is present only when `scope` is non-nil. The envelope keys
   win over a colliding key in `fields`."
  ([verb qn fields]
   (action-plan-request verb qn nil fields))
  ([verb qn scope fields]
   (cond-> (merge fields {:command command :verb verb :qn qn})
     scope (assoc :scope scope))))

(def ActionPlanRequest
  "An action_plan request envelope with the verb's own fields."
  [:map
   [:command [:= command]]
   [:verb :string]
   [:qn :string]
   [:scope {:optional true} :string]])

(m/=> action-plan-request
      [:function
       [:=> [:cat :string :string [:maybe :map]] ActionPlanRequest]
       [:=> [:cat :string :string [:maybe :string] [:maybe :map]] ActionPlanRequest]])
