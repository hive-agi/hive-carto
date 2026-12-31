;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.multi.envelope
  "Decode a handler's MCP text envelope back to data, and classify it.

   One implementation, one operation - a plain fn, not a port. The batch layer
   answers with ONE JSON document; without this decode it would answer with N
   JSON strings nested inside one."
  (:require [hive-carto.cartography.handlers.common :as common]))

(defn decode
  "MCP text result -> {:result data :ok? bool}.

   A JSON object payload carrying :error is not ok. A payload that is not a
   JSON object is returned verbatim and counts as ok: the handler did answer,
   and only an :error key means it refused."
  [resp]
  (let [txt (:text resp)]
    (if-not (string? txt)
      {:result resp
       :ok?    (not (and (map? resp) (contains? resp :error)))}
      (let [read-str (common/try-resolve 'clojure.data.json/read-str)
            decoded  (when read-str
                       (try (read-str txt :key-fn keyword)
                            (catch Exception _ nil)))]
        (if (map? decoded)
          {:result decoded :ok? (not (contains? decoded :error))}
          {:result (if (nil? decoded) txt decoded) :ok? true})))))
