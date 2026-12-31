;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.test-support.contract-io
  "Read a var's registered `m/=>` contract back as its input and output
   schemas, so a schema-derived facet is driven by the SAME contract the
   source declares instead of a test-local copy that can drift from it."
  (:require [malli.core :as m]))

(defn- arity
  "The `n`th arity (0-based) of the function schema registered for `v`."
  [v n]
  (let [{:keys [ns name]} (meta v)
        s (m/schema (get-in (m/function-schemas) [(ns-name ns) name :schema]))]
    (when-not s
      (throw (ex-info "no m/=> contract registered" {:var v})))
    (nth (if (= :function (m/type s)) (m/children s) [s]) n)))

(defn in
  "Input (:cat) schema of `v`'s contract, arity `n` (default 0)."
  ([v] (in v 0))
  ([v n] (first (m/children (arity v n)))))

(defn out
  "Output schema of `v`'s contract, arity `n` (default 0)."
  ([v] (out v 0))
  ([v n] (second (m/children (arity v n)))))
