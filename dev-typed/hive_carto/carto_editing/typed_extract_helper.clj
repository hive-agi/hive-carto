(ns ^:typed.clojure hive-carto.carto-editing.typed-extract-helper
  "Typed wire-contract witness for Carto's extract-helper command.

   The alias is projected from :carto/extract-helper-args, so Malli remains
   the command's single schema source. This checks wire composition only;
   it does not claim arbitrary helper extraction preserves behaviour."
  (:require [typed.clojure :as t]
            [hive-spi.schema.registry]
            [hive-spi.schema.typed-ann :as ta]
            [hive-carto.cartography.op-schemas]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ta/defalias-schema ExtractHelperArgs :carto/extract-helper-args)

(t/ann command-preview? [ExtractHelperArgs :-> t/Bool])
(defn command-preview?
  "Wire-level preview selection; the Carto command is preview-safe by default."
  [args]
  (cond
    (= "preview" (:mode args)) true
    (or (= "apply" (:mode args))
        (= "commit" (:mode args))) false
    :else (not= false (:preview? args))))

(ta/ann-op plan-extract-helper :carto/extract-helper-args)
(defn plan-extract-helper
  "Type-checked command-boundary exemplar over schema-derived input."
  [args]
  {:ok {:command "extract-helper"
        :preview? (command-preview? args)}})
