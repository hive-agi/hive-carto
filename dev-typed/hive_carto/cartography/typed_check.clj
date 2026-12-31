(ns ^:typed.clojure hive-carto.cartography.typed-check
  "check: clojure -M:typed -e \"(require 'typed.clojure)(typed.clojure/check-ns-clj 'hive-carto.cartography.typed-check)\""
  (:require [typed.clojure :as t]
            [hive-spi.schema.registry]
            [hive-spi.schema.typed-ann :as ta]
            [hive-carto.cartography.op-schemas]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ta/defalias-schema WriteFormArgs :carto/write-form-args)
(ta/defalias-schema QnArgs :carto/qn-args)

(ta/ann-op handle-write-form :carto/write-form-args)
(defn handle-write-form [_args] {:ok :written})

(ta/ann-op handle-qn :carto/qn-args)
(defn handle-qn [_args] {:error :parse/schema-violation})

(t/ann read-qn [QnArgs :-> t/Any])
(defn read-qn [args] (:qn args))
