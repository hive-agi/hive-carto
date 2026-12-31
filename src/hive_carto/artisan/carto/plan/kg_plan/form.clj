;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.plan.kg-plan.form
  "Pure KG tx plans for single-form cartography mutations."
  (:require [hive-carto.artisan.carto.plan.kg-plan.common :as c]
            [malli.core :as m]))

(defn replace-plan
  [{:keys [qn new-body] :as intent} {:keys [old-body form-text] :as resolved}]
  (let [old-body'   (or old-body form-text (:source resolved))
        old-hash    (c/content-hash old-body')
        new-hash    (c/content-hash new-body)
        old-id      (c/form-id (assoc resolved :qn qn))
        new-id      (if (= old-hash new-hash)
                      old-id
                      (c/stable-id "form" {:qn qn :hash new-hash}))
        ns-id       (c/namespace-id (:ns (c/qn->parts qn)))
        changed?    (not= old-id new-id)
        payload     {:intent intent :resolved resolved
                     :old-form-id old-id :new-form-id new-id}]
    {:kg.tx/id   (c/tx-id :kg.tx/replace-form payload)
     :kg.tx/op   :kg.tx/replace-form
     :mode       :indexed
     :intent     intent
     :resolved   resolved
     :forms      [{:old-form-id old-id :new-form-id new-id :qn qn
                   :old-hash old-hash :new-hash new-hash
                   :changed? (not= old-hash new-hash)}]
     :locations  [(select-keys resolved [:file :line :col])]
     :adds       (cond-> [(c/entity-fact new-id :carto/qn qn)
                          (c/entity-fact new-id :carto/content-hash new-hash)
                          (c/relation-fact ns-id :contains new-id)]
                   changed?
                   (conj (c/relation-fact new-id :derived-from old-id)
                         (c/relation-fact new-id :supersedes old-id)))
     :retracts   (cond-> [] changed? (conj (c/entity-fact old-id :carto/active? true)))
     :provenance (cond-> [(c/relation-fact new-id :implements old-id
                                           {:source :cartography/write-form})]
                   changed?
                   (conj (c/relation-fact new-id :supersedes old-id
                                          {:source :cartography/write-form})))}))

(defn insert-plan
  [{:keys [file new-body after before qn ns] :as intent} resolved]
  (let [parts     (or (c/qn->parts qn) {:ns ns :name (:name resolved)})
        qn'       (or qn (when (and (:ns parts) (:name parts))
                           (str (:ns parts) "/" (:name parts))))
        new-hash  (c/content-hash new-body)
        new-id    (c/stable-id "form" {:qn qn' :file file :hash new-hash})
        ns-id     (c/namespace-id (or (:ns parts) file))
        anchor-id (or (:anchor-form-id resolved) (:anchor-entry-id resolved))
        payload   {:intent intent :resolved resolved :new-form-id new-id}]
    {:kg.tx/id   (c/tx-id :kg.tx/insert-form payload)
     :kg.tx/op   :kg.tx/insert-form
     :mode       (:mode resolved :indexed)
     :intent     intent
     :resolved   resolved
     :forms      [{:new-form-id new-id :qn qn' :hash new-hash}]
     :locations  [{:file file :after after :before before}]
     :adds       (cond-> [(c/entity-fact new-id :carto/qn qn')
                          (c/entity-fact new-id :carto/content-hash new-hash)
                          (c/relation-fact ns-id :contains new-id)]
                   anchor-id
                   (conj (c/relation-fact new-id :derived-from anchor-id
                                          {:anchor (or after before)})))
     :retracts   []
     :provenance (cond-> [(c/relation-fact new-id :implements ns-id
                                           {:source :cartography/insert-form})]
                   anchor-id
                   (conj (c/relation-fact new-id :depends-on anchor-id
                                          {:source :cartography/insert-form})))}))

(defn delete-plan
  [{:keys [qn] :as intent} resolved]
  (let [old-id  (c/form-id (assoc resolved :qn qn))
        payload {:intent intent :resolved resolved :old-form-id old-id}]
    {:kg.tx/id   (c/tx-id :kg.tx/delete-form payload)
     :kg.tx/op   :kg.tx/delete-form
     :mode       :indexed
     :intent     intent
     :resolved   resolved
     :forms      [{:old-form-id old-id :qn qn}]
     :locations  [(select-keys resolved [:file :line :col])]
     :adds       [(c/entity-fact old-id :carto/active? false)]
     :retracts   [(c/entity-fact old-id :carto/active? true)]
     :provenance [(c/relation-fact old-id :supersedes old-id
                                   {:source :cartography/delete-form})]}))

(def FormIntent
  "A single-form write intent."
  [:map
   [:qn {:optional true} [:maybe :string]]
   [:new-body {:optional true} [:maybe :string]]
   [:file {:optional true} [:maybe :string]]
   [:ns {:optional true} [:maybe :string]]])

(def Resolved
  "What resolution found for the target form."
  [:map
   [:file {:optional true} [:maybe :string]]
   [:line {:optional true} [:maybe :int]]
   [:col {:optional true} [:maybe :int]]])

(m/=> replace-plan [:=> [:cat FormIntent Resolved] c/KgPlan])

(m/=> insert-plan [:=> [:cat FormIntent Resolved] c/KgPlan])

(m/=> delete-plan [:=> [:cat FormIntent Resolved] c/KgPlan])
