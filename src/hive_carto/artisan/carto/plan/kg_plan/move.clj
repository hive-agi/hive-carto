;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.plan.kg-plan.move
  "Pure KG tx plan for moving forms between namespaces."
  (:require [hive-carto.artisan.carto.plan.kg-plan.common :as c]
            [malli.core :as m]))

(defn- planned-form
  [target-ns form]
  (let [{:keys [qn source]} form
        old-id (c/form-id form)
        new-id (c/stable-id "form" {:qn qn
                                    :target-ns target-ns
                                    :hash (c/content-hash source)})]
    (assoc form :old-form-id old-id :new-form-id new-id)))

(defn- add-facts
  [target-ns-id target-ns planned-forms requires-needed inbound]
  (vec
   (concat
    (for [{:keys [qn new-form-id]} planned-forms]
      (c/entity-fact new-form-id :carto/qn
                     (str target-ns "/" (:name (c/qn->parts qn)))))
    (for [{:keys [source new-form-id]} planned-forms]
      (c/entity-fact new-form-id :carto/content-hash (c/content-hash source)))
    (for [{:keys [new-form-id]} planned-forms]
      (c/relation-fact target-ns-id :contains new-form-id))
    (for [{:keys [new-form-id old-form-id]} planned-forms]
      (c/relation-fact new-form-id :derived-from old-form-id))
    (for [{:keys [new-form-id old-form-id]} planned-forms]
      (c/relation-fact new-form-id :supersedes old-form-id))
    (for [req requires-needed]
      (c/relation-fact target-ns-id :depends-on (c/namespace-id req)))
    (for [{:keys [from to]} inbound]
      (c/relation-fact from :depends-on to {:retained? true})))))

(defn- provenance-facts
  [planned-forms]
  (vec
   (concat
    (for [{:keys [new-form-id old-form-id]} planned-forms]
      (c/relation-fact new-form-id :supersedes old-form-id
                       {:source :cartography/move-forms}))
    (for [{:keys [new-form-id old-form-id]} planned-forms]
      (c/relation-fact new-form-id :derived-from old-form-id
                       {:source :cartography/move-forms})))))

(defn plan
  [{:keys [target-ns] :as intent}
   {:keys [forms target-file requires-needed inbound] :as resolved}]
  (let [target-ns-id (c/namespace-id target-ns)
        pforms       (mapv #(planned-form target-ns %) forms)
        payload      {:intent intent :resolved resolved
                      :forms (mapv #(select-keys %
                                                  [:qn :old-form-id :new-form-id])
                                    pforms)}]
    {:kg.tx/id   (c/tx-id :kg.tx/move-form payload)
     :kg.tx/op   :kg.tx/move-form
     :mode       :indexed
     :intent     intent
     :resolved   resolved
     :forms      pforms
     :locations  (into [{:file target-file :target-ns target-ns}]
                       (map #(select-keys % [:file :qn]) pforms))
     :adds       (add-facts target-ns-id target-ns pforms requires-needed inbound)
     :retracts   (mapv #(c/entity-fact (:old-form-id %) :carto/active? true)
                       pforms)
     :provenance (provenance-facts pforms)}))

(def MoveIntent
  [:map [:target-ns :string]])

(def MoveResolved
  "The forms to move and what the target needs."
  [:map
   [:forms [:sequential [:map [:qn :string] [:source {:optional true} [:maybe :string]]]]]
   [:target-file {:optional true} [:maybe :string]]
   [:requires-needed {:optional true} [:maybe [:sequential :string]]]
   [:inbound {:optional true} [:maybe [:sequential [:map [:from :any] [:to :any]]]]]])

(m/=> plan [:=> [:cat MoveIntent MoveResolved] c/KgPlan])
