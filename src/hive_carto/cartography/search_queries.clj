;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.search-queries
  "How a search request's `:queries` param reads: the one derivation the
   param guard and the search handlers share. Pure."
  (:require [clojure.string :as str]
            [hive-carto.cartography.handlers.multi.op :as op]))

(defn coerce-queries
  "`:queries` as a vector of distinct, trimmed, non-blank strings. Accepts a
   sequential of strings, its array text (`[\"a\", \"b\"]`, as a forwarding
   host stringifies it, read by `op/decode-text`), or one plain query string.
   nil, blank input, array text that does not read, and non-string elements
   answer no query."
  [v]
  (let [v (if (and (string? v) (str/starts-with? (str/triml v) "["))
            (:ok (op/decode-text v))
            v)
        xs (cond (string? v) [v] (sequential? v) v :else [])]
    (into [] (comp (filter string?) (map str/trim) (remove str/blank?) (distinct)) xs)))

(defn some-query?
  "True when `queries` carries at least one query by `coerce-queries`."
  [queries]
  (boolean (seq (coerce-queries queries))))