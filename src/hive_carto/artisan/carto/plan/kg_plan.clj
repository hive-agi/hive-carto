;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.plan.kg-plan
  "Thin façade for graph-first cartography transaction planning."
  (:require [hive-carto.artisan.carto.plan.kg-plan.common :as common]
            [hive-carto.artisan.carto.plan.kg-plan.form :as form]
            [hive-carto.artisan.carto.plan.kg-plan.move :as move]
            [hive-carto.artisan.carto.plan.kg-plan.projection :as projection]
            [malli.core :as m]))

(def tx-ops common/tx-ops)
(def content-hash #'common/content-hash)
(def qn->parts #'common/qn->parts)
(def summarize-plan #'common/summarize-plan)
(def compile-patch #'projection/compile-patch)
(def compile-io-effects #'projection/compile-io-effects)
(def io-effects-summary #'projection/io-effects-summary)

(defn plan
  [op intent resolved]
  (case op
    :kg.tx/replace-form (form/replace-plan intent resolved)
    :kg.tx/insert-form  (form/insert-plan intent resolved)
    :kg.tx/delete-form  (form/delete-plan intent resolved)
    :kg.tx/move-form    (move/plan intent resolved)))

(m/=> plan [:=> [:cat common/TxOp :map :map] common/KgPlan])
