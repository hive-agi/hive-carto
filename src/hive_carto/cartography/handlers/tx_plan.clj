;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.tx-plan
  "Handler-facing helpers for carto KG tx planning lifecycle."
  (:require [hive-carto.cartography.handlers.common :refer [try-resolve]]
            [hive-carto.artisan.carto.plan.kg-plan :as kg-plan]
            [hive-carto.carto-editing.patch :as patch]
            [hive-shape.parse.forms :as parse-forms]
            [hive-dsl.result :refer [rescue]]
            [hive-carto.carto-editing.write-seam :as write-seam]))

(defn emit!
  [event-id payload]
  (when-let [dispatch (write-seam/ensured (try-resolve 'hive.events/dispatch-sync))]
    (rescue nil
      (dispatch [event-id payload]))))

(defn bundle
  [op intent resolved]
  (let [kg-plan    (kg-plan/plan op intent resolved)
        patch-plan (kg-plan/compile-patch kg-plan)
        effects    (kg-plan/compile-io-effects kg-plan patch-plan)]
    {:kg-plan    kg-plan
     :patch-plan patch-plan
     :io-effects effects
     :summaries  {:kg-plan-summary    (kg-plan/summarize-plan kg-plan)
                  :patch-summary      (patch/patch-summary patch-plan)
                  :io-effects-summary (kg-plan/io-effects-summary effects)}}))

(defn form-name-from-body
  [body]
  (some->> (parse-forms/file-outline body)
           :forms
           (remove #(= :ns (:type %)))
           first
           :name))

(defn ns-from-source
  [source]
  (some-> (parse-forms/file-outline source) :ns))

(defn emit-planned!
  [{:keys [kg-plan patch-plan io-effects]}]
  (emit! :carto/intent-created (:intent kg-plan))
  (emit! :kg/tx-planned kg-plan)
  (emit! :carto/patch-compiled
         {:kg-tx-id (:kg.tx/id kg-plan)
          :summary  (patch/patch-summary patch-plan)})
  (emit! :io/effects-applied
         {:kg-tx-id (:kg.tx/id kg-plan)
          :summary  (kg-plan/io-effects-summary io-effects)}))

(defn emit-verified!
  [bundle command]
  (let [payload {:kg-tx-id (get-in bundle [:kg-plan :kg.tx/id])
                 :command  command}]
    (emit! :verify/passed payload)
    (emit! :kg/tx-committed payload)))
