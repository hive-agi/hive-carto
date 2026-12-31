;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.move-forms-tx
  "KG tx planning helper for move-forms façade."
  (:require [hive-carto.artisan.carto.plan.kg-plan :as kg-plan]
            [hive-carto.carto-editing.patch :as patch]))

(defn bundle
  [intent resolved]
  (let [kg-plan    (kg-plan/plan :kg.tx/move-form intent resolved)
        patch-plan (kg-plan/compile-patch kg-plan)
        effects    (kg-plan/compile-io-effects kg-plan patch-plan)]
    {:kg-plan    kg-plan
     :patch-plan patch-plan
     :io-effects effects
     :summaries  {:kg-plan-summary    (kg-plan/summarize-plan kg-plan)
                  :patch-summary      (patch/patch-summary patch-plan)
                  :io-effects-summary (kg-plan/io-effects-summary effects)}}))
