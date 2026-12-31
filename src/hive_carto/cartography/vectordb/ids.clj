;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.vectordb.ids
  "Pure, host-independent identity helpers for carto snippets: id
   coercion, content hashing for deduplication, and id minting. No store,
   no port."
  (:require [clojure.string :as str]))

(defn distinct-ids
  "Coerce an id argument to a vector of DISTINCT ids.

   Total over set | vector | seq | nil | a single bare id.

   Cf. `artisan.carto.read.edge-helpers/normalize-ids`, which lifts and
   vectorises the same shapes but does NOT dedupe."
  [ids]
  (cond
    (nil? ids)  []
    (coll? ids) (into [] (distinct) ids)
    :else       [ids]))

(defn content-hash
  "Compute SHA-256 hash of content for deduplication.
   Pure and host-independent; preserves the legacy normalization contract."
  [content]
  (let [content-str (if (string? content) content (pr-str content))
        normalized  (-> content-str
                        str/trim
                        (str/replace #"[ \t]+" " ")
                        (str/replace #"\n+" "\n"))
        digest      (java.security.MessageDigest/getInstance "SHA-256")
        hash-bytes  (.digest digest (.getBytes normalized "UTF-8"))]
    (apply str (map #(format "%02x" %) hash-bytes))))

(defn generate-id
  "Generate a unique timestamped ID for carto snippets.
   Pure host-independent compatibility helper."
  []
  (let [ts         (java.time.LocalDateTime/now)
        fmt        (java.time.format.DateTimeFormatter/ofPattern "yyyyMMddHHmmss")
        random-hex (format "%08x" (rand-int Integer/MAX_VALUE))]
    (str (.format ts fmt) "-" random-hex)))
