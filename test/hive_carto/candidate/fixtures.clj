;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.candidate.fixtures
  (:require [hive-contracts.candidate.world :as world]))

(defn snapshot-ref
  ([system ch]
   (snapshot-ref system ch "candidate-lineage"))
  ([system ch lineage]
   {:snapshot/system system
    :snapshot/id (str (name system) "-" ch)
    :snapshot/hash (apply str (repeat 64 ch))
    :snapshot/lineage lineage
    :snapshot/as-of (str (name system) "-as-of-" ch)}))

(defn sealed-world
  ([ch]
   (sealed-world ch "candidate-lineage"))
  ([ch lineage]
   (:ok
    (world/seal-world
     {:world/version 1
      :world/source (snapshot-ref :git ch lineage)
      :world/carto (snapshot-ref :carto ch lineage)
      :world/action-algebra (snapshot-ref :action-algebra ch lineage)}))))

