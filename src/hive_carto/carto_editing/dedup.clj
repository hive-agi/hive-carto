;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.dedup
  "Confidence-max deduplication shared by the carto neighbor-list paths.

   Leaf namespace: pure, no requires.")

(defn dedup-by-max-confidence
  "Collapse items of `coll` sharing `(key-fn item)` into one, keeping the item
   with the greatest `(conf-fn item)`. A nil confidence scores as 0.0. Ties keep
   the earliest item. The result preserves first-appearance order of keys.
   Returns a vector. Pure."
  [key-fn conf-fn coll]
  (let [score (fn [item] (double (or (conf-fn item) 0.0)))
        best  (reduce (fn [m item]
                        (let [k   (key-fn item)
                              cur (get m k)]
                          (if (and cur (>= (score cur) (score item)))
                            m
                            (assoc m k item))))
                      {}
                      coll)]
    (into [] (map best) (distinct (map key-fn coll)))))
