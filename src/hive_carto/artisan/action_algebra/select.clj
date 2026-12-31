;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.select
  "Selection primitives over candidate sequences."
  (:require [malli.core :as m]))

(defn sole
  "The only element of `xs`, or nil when `xs` holds none or more than one.
   Realises at most two elements of `xs`."
  [xs]
  (when (= 1 (bounded-count 2 xs))
    (first xs)))

(m/=> sole [:=> [:cat [:maybe [:fn seqable?]]] :any])
