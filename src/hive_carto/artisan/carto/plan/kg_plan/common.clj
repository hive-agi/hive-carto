;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.plan.kg-plan.common
  "Shared pure helpers for cartography KG tx planning."
  (:require [clojure.string :as str]
            [malli.core :as m])
  (:import [java.security MessageDigest]))

(def tx-ops
  #{:kg.tx/move-form
    :kg.tx/replace-form
    :kg.tx/insert-form
    :kg.tx/delete-form})

(defn- sha256
  [s]
  (let [digest (.digest (MessageDigest/getInstance "SHA-256")
                        (.getBytes (str s) "UTF-8"))]
    (apply str (map #(format "%02x" (bit-and % 0xff)) digest))))

(defn content-hash [s]
  (sha256 (or s "")))

(defn stable-id [prefix payload]
  (str prefix ":" (subs (sha256 (pr-str payload)) 0 24)))

(defn qn->parts
  [qn]
  (when-not (str/blank? qn)
    (if-let [idx (str/last-index-of (str qn) "/")]
      {:ns (subs qn 0 idx) :name (subs qn (inc idx))}
      {:ns nil :name (str qn)})))

(defn form-id
  [{:keys [form-id entry-id qn file line col]}]
  (or form-id
      entry-id
      (stable-id "form" {:qn qn :file file :line line :col col})))

(defn namespace-id [ns-str]
  (stable-id "ns" {:ns ns-str}))

(defn tx-id [op payload]
  (stable-id "kg-tx" (assoc payload :kg.tx/op op)))

(defn relation-fact
  [from relation to & [attrs]]
  (merge {:from from :relation relation :to to} attrs))

(defn entity-fact
  [e a v & [attrs]]
  (merge {:e e :a a :v v} attrs))

(defn summarize-plan
  [plan]
  {:tx-id      (:kg.tx/id plan)
   :op         (:kg.tx/op plan)
   :mode       (:mode plan)
   :adds       (count (:adds plan))
   :retracts   (count (:retracts plan))
   :provenance (count (:provenance plan))
   :forms      (count (:forms plan))
   :files      (vec (sort (set (keep :file (:locations plan)))))})

(def Sha256Hex
  "64 lowercase hex chars."
  [:re #"^[0-9a-f]{64}$"])

(def StableId
  "`<prefix>:<24 hex>` as `stable-id` mints it."
  [:re #"^.*:[0-9a-f]{24}$"])

(def TxOp
  "A KG tx op keyword."
  (into [:enum] (sort tx-ops)))

(def RelationFact
  [:map [:from :any] [:relation :keyword] [:to :any]])

(def EntityFact
  [:map [:e :any] [:a :keyword] [:v :any]])

(def KgPlan
  "A KG tx plan as the form/move planners build it."
  [:map
   [:kg.tx/id StableId]
   [:kg.tx/op TxOp]
   [:mode :keyword]
   [:intent :map]
   [:resolved :map]
   [:forms [:vector :map]]
   [:locations [:vector :map]]
   [:adds [:vector :map]]
   [:retracts [:vector EntityFact]]
   [:provenance [:vector RelationFact]]])

(def PlanSummary
  [:map
   [:tx-id :any] [:op :any] [:mode :any]
   [:adds :int] [:retracts :int] [:provenance :int] [:forms :int]
   [:files [:vector :any]]])

(m/=> content-hash [:=> [:cat :any] Sha256Hex])

(m/=> stable-id [:=> [:cat :any :any] StableId])

(m/=> qn->parts [:=> [:cat [:maybe :string]]
                 [:maybe [:map [:ns [:maybe :string]] [:name :string]]]])

(m/=> form-id [:=> [:cat :map] :any])

(m/=> namespace-id [:=> [:cat :any] StableId])

(m/=> tx-id [:=> [:cat :any [:maybe :map]] StableId])

(m/=> relation-fact [:function
                     [:=> [:cat :any :any :any] [:map [:from :any] [:relation :any] [:to :any]]]
                     [:=> [:cat :any :any :any [:maybe :map]] [:map [:from :any] [:relation :any] [:to :any]]]])

(m/=> entity-fact [:function
                   [:=> [:cat :any :any :any] [:map [:e :any] [:a :any] [:v :any]]]
                   [:=> [:cat :any :any :any [:maybe :map]] [:map [:e :any] [:a :any] [:v :any]]]])

(m/=> summarize-plan [:=> [:cat [:maybe :map]] PlanSummary])
