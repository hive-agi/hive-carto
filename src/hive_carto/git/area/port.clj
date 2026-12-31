;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.git.area.port
  "One read capability: resolve a file's qualified form spans in a scope.")

(defprotocol IFormSpans
  (spans-of [this scope abs-path]
    "Result of a vector of {:qn :start :end}, or a typed error when unavailable."))
