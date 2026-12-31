;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.plan.kg-plan.projection
  "Project KG tx plans into CartoPatch and IO effect descriptors."
  (:require [hive-carto.artisan.carto.plan.kg-plan.common :as c]
            [hive-carto.artisan.carto.kernel.patch :as patch]
            [malli.core :as m]))

(defn- replace-patch [kg-plan]
  (patch/carto-patch :patch/replace-form
                     {:qn (get-in kg-plan [:intent :qn])
                      :new-body (get-in kg-plan [:intent :new-body])}))

(defn- insert-patch [kg-plan]
  (patch/carto-patch :patch/insert-form
                     {:file (get-in kg-plan [:intent :file])
                      :body (get-in kg-plan [:intent :new-body])
                      :after (get-in kg-plan [:intent :after])}))

(defn- move-patches
  [{:keys [resolved forms]}]
  (let [{:keys [target-file target-exists? requires-needed source-files
                target-ns re-exports]} resolved
        create-op (when-not target-exists?
                    (patch/carto-patch :patch/create-file
                                       {:file target-file
                                        :ns-form (str "(ns " target-ns ")\n")}))]
    (concat
     [create-op]
     (for [req requires-needed]
       (patch/carto-patch :patch/add-require
                          {:file target-file :ns req :as nil}))
     (for [{:keys [source]} forms]
       (patch/carto-patch :patch/insert-form
                          {:file target-file :body source :after nil}))
     (for [{:keys [qn]} forms]
       (patch/carto-patch :patch/delete-form {:qn qn}))
     (for [src source-files :when (not= src target-file)]
       (patch/carto-patch :patch/add-require
                          {:file src :ns target-ns :as nil}))
     (for [{:keys [source-file name]} re-exports]
       (patch/carto-patch :patch/insert-form
                          {:file source-file
                           :body (str "(def " name " " target-ns "/" name ")")
                           :after nil})))))

(defn compile-patch
  [kg-plan]
  (case (:kg.tx/op kg-plan)
    :kg.tx/replace-form (replace-patch kg-plan)
    :kg.tx/insert-form  (insert-patch kg-plan)
    :kg.tx/delete-form  (patch/carto-patch :patch/delete-form
                                           {:qn (get-in kg-plan [:intent :qn])})
    :kg.tx/move-form    (apply patch/concat-patch (move-patches kg-plan))))

(defn- patch-file [op]
  (or (:file op)
      (some-> op :qn c/qn->parts :ns)))

(defn compile-io-effects
  [kg-plan patch-plan]
  (mapv (fn [op]
          {:effect   :file/write
           :op       (:adt/variant op)
           :file     (patch-file op)
           :kg-tx-id (:kg.tx/id kg-plan)
           :form-id  (or (:new-form-id (first (:forms kg-plan)))
                         (:old-form-id (first (:forms kg-plan))))})
        (patch/flatten-patch patch-plan)))

(defn io-effects-summary
  [effects]
  {:effects (count effects)
   :writes  (count (filter #(= :file/write (:effect %)) effects))
   :files   (vec (sort (set (keep :file effects))))})

(def IoEffect
  [:map
   [:effect [:= :file/write]]
   [:op :keyword]
   [:file [:maybe :string]]
   [:kg-tx-id :any]
   [:form-id :any]])

(m/=> compile-patch [:=> [:cat c/KgPlan] patch/CartoPatchSchema])

(m/=> compile-io-effects [:=> [:cat [:maybe :map] patch/CartoPatchSchema] [:vector IoEffect]])

(m/=> io-effects-summary [:=> [:cat [:sequential :map]]
                          [:map [:effects :int] [:writes :int] [:files [:vector :any]]]])
