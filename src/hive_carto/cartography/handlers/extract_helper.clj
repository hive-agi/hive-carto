;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.extract-helper
  "Carto handler for atomic shared-helper extraction."
  (:require [hive-dsl.result :as r]
            [hive-carto.carto-editing.extract-helper :as extract]
            [hive-carto.cartography.config :as config]
            [hive-carto.cartography.handlers.common :refer [text-result]]))

(def ^:private field-remedy
  "What the caller passes for each extract-helper field a plan was refused on."
  {:target-ns       "pass :target-ns, the namespace that will hold the shared helper"
   :target-file     "pass :target-file, the absolute path of that namespace's file"
   :helper-body     "pass :helper-body, the full top-level source of the helper form"
   :caller-rewrites (str "pass :caller-rewrites, a non-empty vector of"
                         " {:qn :file :new-body}, one per caller form to rewrite")
   :delete-qns      (str "pass :delete-qns, a non-empty vector of {:qn :file},"
                         " the local duplicate definitions to remove")})

(defn- refusal-message
  "Readable cause and next step for an extract-helper refusal ERROR / DETAIL.
   SENT-MODE is the :mode the caller sent: a bad mode is named as sent, not as
   the internal keyword the core maps every unknown mode to."
  [error detail sent-mode]
  (let [{:keys [field reason mode]} detail]
    (cond
      field (str "extract-helper refused: "
                 (if reason (str (name field) " is " (name reason)) (str (name field) " is missing"))
                 "; " (get field-remedy field (str "pass a valid :" (name field))) ".")
      mode  (str "extract-helper refused: unknown mode " (pr-str (or sent-mode mode))
                 "; pass :mode preview, apply or commit.")
      :else (str error))))

(defn handle-extract-helper
  "Plan or apply a shared-helper extraction transaction. A refusal answers a
   readable :error naming the field and what to pass, with the keyword kept as
   :reason."
  [{:keys [scope preview? mode] :as params}]
  (let [pid    (config/resolve-scope-or-pwd scope)
        command-params (cond-> (assoc params :scope pid)
                         (nil? mode) (assoc :preview? (if (nil? preview?) true preview?)))
        result (extract/apply! command-params)]
    (if (r/ok? result)
      (text-result (assoc (:ok result) :command "extract-helper" :scope pid))
      (let [detail (dissoc result :error)]
        (text-result {:command "extract-helper"
                      :ok? false
                      :error (refusal-message (:error result) detail mode)
                      :reason (:error result)
                      :detail detail})))))
