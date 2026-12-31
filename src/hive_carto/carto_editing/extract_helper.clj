;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.extract-helper
  "Plan, preview, and atomically apply a shared-helper extraction."
  (:require [hive-dsl.result :as r]
            [hive-carto.carto-editing.extract-helper.compiler :as compiler]
            [hive-carto.carto-editing.extract-helper.model :as model]
            [hive-carto.carto-editing.extract-helper.ports :as ports]
            [hive-carto.carto-editing.recipe :as recipe]
            [malli.core :as m]))

(def ExtractHelperResult
  [:or
   [:map {:closed false} [:ok :map]]
   [:map {:closed false} [:error :keyword]]])

(defn- resolved-target-exists?
  [file-state intent]
  (if (nil? (:target-exists? intent))
    (boolean (ports/target-file-exists? file-state (:target-file intent)))
    (boolean (:target-exists? intent))))

(defn- compile-request
  [file-state params]
  (let [intent  (model/intent params)
        invalid (model/invalid-intent intent)]
    (if invalid
      (r/err :invalid-extract-helper invalid)
      (let [target-exists? (resolved-target-exists? file-state intent)
            plan           (compiler/compile-plan intent target-exists?)]
        (r/ok (model/plan-data plan))))))

(defn plan
  "Build a complete extract-helper plan. Target-file state is resolved at the port."
  ([params]
   (plan (ports/default-target-file-state) params))
  ([file-state params]
   (compile-request file-state params)))

(defn- execution-mode
  [{:keys [mode preview?] :as params}]
  (case mode
    (:preview "preview") :preview
    (:apply :commit "apply" "commit") :apply
    nil (if (contains? params :preview?)
          (if preview? :preview :apply)
          :preview)
    ::invalid))

(defn- transaction-options
  [{:keys [scope verify-load? rollback-on-load-fail?]}]
  (cond-> {:scope scope}
    verify-load? (assoc :verify-load? true)
    rollback-on-load-fail? (assoc :rollback-on-load-fail? true)))

(defn- applied-response
  [plan-data applied]
  (if (r/ok? applied)
    (r/ok (merge (dissoc plan-data :patch)
                 {:preview? false :apply (:ok applied)}))
    applied))

(defmulti execute-plan
  "Execute a resolved plan by wire-level mode."
  (fn [mode _transaction _plan-data _params] mode))

(defmethod execute-plan :preview
  [_ _ plan-data _]
  (r/ok (assoc plan-data :preview? true)))

(defmethod execute-plan :apply
  [_ transaction plan-data params]
  (applied-response plan-data
                    (ports/commit-patch! transaction (:patch plan-data)
                                         (transaction-options params))))

(defmethod execute-plan :default
  [mode _ _ _]
  (r/err :invalid-extract-helper-mode {:mode mode}))

(defn apply!
  "Preview or commit an extract-helper plan through injected effect ports."
  ([params]
   (apply! (ports/default-target-file-state)
           (ports/default-patch-transaction)
           params))
  ([file-state transaction params]
   (let [planned (plan file-state params)]
     (if (r/err? planned)
       planned
       (execute-plan (execution-mode params) transaction (:ok planned) params)))))

(defn- recipe-patch
  [params]
  (let [intent  (model/intent params)
        invalid (model/invalid-intent intent)]
    (cond
      invalid
      {:error (str "invalid extract-helper input: " (:field invalid))}

      (nil? (:target-exists? intent))
      {:error "extract-helper recipe requires resolved :target-exists?"}

      :else
      (:patch (compiler/compile-plan intent (boolean (:target-exists? intent)))))))

(recipe/defrecipe extract-shared-helper
  "Compile a resolved shared-helper extraction into a composable CartoPatch."
  {:tags [:carto :extract-helper :transaction]
   :obligations #{}}
  [params]
  (recipe-patch params))

(m/=> plan [:=> [:cat [:map]] ExtractHelperResult])
(m/=> apply! [:function
               [:=> [:cat [:map]] ExtractHelperResult]
               [:=> [:cat :any :any [:map]] ExtractHelperResult]])
