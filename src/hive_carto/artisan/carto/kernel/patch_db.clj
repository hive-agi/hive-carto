;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.kernel.patch-db
  "Pure read model over CartoPatch transaction projections."
  (:require [hive-carto.artisan.carto.kernel.patch :as patch]
            [hive-carto.runtime.ports :as ports]
            [malli.core :as m]))

(defn patch-db
  "Project a CartoPatch into a queryable value map. No effects."
  ([carto-patch]
   (patch-db carto-patch {}))
  ([carto-patch opts]
   (let [tx-data (patch/patch->tx-data carto-patch opts)]
     {:carto.db/tx-data tx-data
      :carto.db/by-variant (group-by :carto.op/variant tx-data)
      :carto.db/by-file (group-by :carto.op/file tx-data)
      :carto.db/by-qn (group-by :carto.op/qn tx-data)})))

(defn tx-data
  "Return ordered Carto op transaction maps from a patch DB value."
  [db]
  (:carto.db/tx-data db))

(defn- attr-matches?
  [op attr expected]
  (and (contains? op attr)
       (let [actual (get op attr)]
         (cond
           (set? expected) (contains? expected actual)
           ;; NOT ifn?: a keyword selector must stay an EQUALITY test, since
           ;; `:else` is where it belongs — widening here would silently turn
           ;; `{:attr :some-keyword}` into a keyword LOOKUP against the value.
           ;; `invokable?` is exactly that line: fn / Var / MultiFn, no data.
           (ports/invokable? expected) (boolean (expected actual))
           :else (= expected actual)))))

(defn matches?
  "True when a transaction op satisfies every selector attr.

   Selector values may be exact values, sets of accepted values, or predicates."
  [selector op]
  (every? (fn [[attr expected]]
            (attr-matches? op attr expected))
          selector))

(defn select-ops
  "Return ordered transaction ops matching selector attrs."
  [db selector]
  (into []
        (filter #(matches? selector %))
        (tx-data db)))

(defn ops-of-variant
  [db variant]
  (get-in db [:carto.db/by-variant variant] []))

(defn touched-files
  "Return concrete files explicitly named by projected ops."
  [db]
  (into #{} (keep :carto.op/file) (tx-data db)))

(defn touched-qns
  "Return qualified symbols explicitly named by projected ops."
  [db]
  (into #{} (keep :carto.op/qn) (tx-data db)))

(def PatchDb
  "The read model `patch-db` projects."
  [:map
   [:carto.db/tx-data [:vector patch/TxMap]]
   [:carto.db/by-variant [:map-of :any [:vector patch/TxMap]]]
   [:carto.db/by-file [:map-of :any [:vector patch/TxMap]]]
   [:carto.db/by-qn [:map-of :any [:vector patch/TxMap]]]])

(def Selector
  "attr -> expected value, set of accepted values, or predicate."
  [:map-of :keyword :any])

(m/=> patch-db [:function
                [:=> [:cat patch/CartoPatchSchema] PatchDb]
                [:=> [:cat patch/CartoPatchSchema [:map [:patch-id {:optional true} :any]]]
                 PatchDb]])

(m/=> tx-data [:=> [:cat [:maybe :map]] [:maybe [:vector :map]]])

(m/=> matches? [:=> [:cat Selector :map] :boolean])

(m/=> select-ops [:=> [:cat [:maybe :map] Selector] [:vector :map]])

(m/=> ops-of-variant [:=> [:cat [:maybe :map] :any] [:vector :map]])

(m/=> touched-files [:=> [:cat [:maybe :map]] [:set :any]])

(m/=> touched-qns [:=> [:cat [:maybe :map]] [:set :any]])

(comment)
