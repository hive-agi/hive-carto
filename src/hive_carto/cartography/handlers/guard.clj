;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.guard
  "carto guard-status and guard-release: inspect the file-guard lock stripes
   and reclaim one from its holder.

   guard-status -> {:held-count n :stripes [{:stripe :holder-id :op :thread
   :liveness :held-ms :files ...}]}.
   guard-release takes :stripe (0 .. stripe-count - 1) or :file, and :force.
   Without force only a dead or abandoned holder is reclaimed; with force a
   live one is too, and its later guarded writes are refused."
  (:require [clojure.string :as str]
            [hive-carto.cartography.handlers.common :refer [text-result error-result]]
            [hive-carto.carto-editing.file-guard :as fg]
            [hive-carto.carto-editing.stripe-lock :as sl]))

(defn- render-view
  "A holder view with keyword values as strings, for the JSON answer."
  [view]
  (when view
    (cond-> view
      (:liveness view) (update :liveness name)
      (:reason view)   (update :reason name))))

(defn- target-stripe
  "The stripe a guard-release call names: :stripe as a number or numeric
   string, else the stripe of :file (or :path). nil when neither is given."
  [{:keys [stripe file path]}]
  (cond
    (number? stripe)                       (long stripe)
    (and (string? stripe)
         (not (str/blank? stripe)))        (parse-long (str/trim stripe))
    (or file path)                         (fg/stripe-index (fg/canonical-path (or file path)))
    :else                                  nil))

(defn- truthy?
  [v]
  (or (true? v) (= "true" (some-> v str str/trim str/lower-case))))

(defn handle-guard-status
  "Every file-guard stripe held right now, with its holder's liveness."
  [_params]
  (let [held (sl/held-stripes)]
    (text-result {:command    "guard-status"
                  :held-count (count held)
                  :stripes    (mapv render-view held)})))

(defn handle-guard-release
  "Reclaim one file-guard stripe from its holder. Params: stripe | file, force."
  [params]
  (let [i      (target-stripe params)
        force? (truthy? (:force params))]
    (cond
      (nil? i)
      (error-result (str "guard-release needs :stripe (0.." (dec sl/stripe-count)
                         ") or :file; carto guard-status lists the held stripes."))

      (not (< -1 i sl/stripe-count))
      (error-result (str "guard-release: stripe " i " is outside 0.." (dec sl/stripe-count) "."))

      :else
      (let [{:keys [released? reason holder]} (sl/reclaim-stripe! i force?)]
        (text-result
         {:command   "guard-release"
          :stripe    i
          :released  released?
          :reason    (name reason)
          :holder    (render-view holder)
          :message   (case reason
                       :not-held           (str "Stripe " i " is not held; nothing to release.")
                       :live-holder        (str "Stripe " i " is held by a live edit ("
                                                (or (:op holder) "unnamed") "). Pass force=true"
                                                " to reclaim it anyway; its later writes are then refused.")
                       :released-meanwhile (str "Stripe " i " was released by its holder meanwhile.")
                       (str "Stripe " i " reclaimed from "
                            (or (:op holder) "an unnamed carto edit")
                            " (" (name reason) "); its later writes are refused."))})))))
