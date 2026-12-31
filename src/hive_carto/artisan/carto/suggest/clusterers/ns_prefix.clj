;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.suggest.clusterers.ns-prefix
  "Name-based clusterer: groups qns by the first token of their fn-name
   after splitting on `-`.

   Rationale: kebab-case naming conventions often encode an implicit
   namespace prefix as the first token (`parse-*`, `render-*`, `http-*`).
   Grouping by that prefix surfaces de-facto sub-modules that a developer
   has already expressed through naming — no edge data required.

   Algorithm per qn `\"full.ns/kebab-fn-name\"`:
     1. Strip the namespace portion → `kebab-fn-name`.
     2. Tokenize on `-` → `[\"kebab\" \"fn\" \"name\"]`.
     3. Key on `tokens[0]`.

   Qns sharing the same first token form one candidate cluster, subject
   to the `:min-size` / `:max-size` gate from opts. The `:edges` key of
   the graph is ignored — this is purely a lexical clusterer.

   Single-token names (no `-` in the fn-name) still produce a group keyed
   on the whole name; such groups are almost always size 1 and will be
   filtered out by `:min-size` in practice, but the logic keeps them to
   preserve the invariant that every input qn lands in exactly one bucket."
  (:require [clojure.string :as str]
            [hive-carto.artisan.carto.suggest.protocols :as p]))

(defn- fn-name
  "Return the fn-name portion of a qn string (everything after `/`).
   If the qn has no `/`, returns the whole string — defensive fallback
   for non-namespaced symbols."
  [qn]
  (let [s (str qn)
        slash (.indexOf s "/")]
    (if (neg? slash)
      s
      (subs s (inc slash)))))

(defn- first-token
  "Return the first `-`-delimited token of a fn-name. Single-token names
   (no `-`) return the whole name — they end up in their own single-member
   bucket, which `:min-size` will typically prune."
  [fname]
  (let [dash (.indexOf ^String fname "-")]
    (if (neg? dash)
      fname
      (subs fname 0 dash))))

(defn- prefix-of
  "Compose `fn-name` and `first-token` to extract the grouping key for a qn."
  [qn]
  (first-token (fn-name qn)))

(defrecord NsPrefixClusterer []
  p/IGraphClusterer
  (cluster [_ {:keys [nodes]} {:keys [min-size max-size]}]
    (let [lo (or min-size 1)
          hi (or max-size Long/MAX_VALUE)]
      (->> (or nodes #{})
           (group-by prefix-of)
           vals
           (map set)
           (filter (fn [s]
                     (let [n (count s)]
                       (and (>= n lo) (<= n hi)))))
           (remove (fn [s] (str/blank? (first s))))
           doall))))

(defmethod p/make-clusterer :ns-prefix [_] (->NsPrefixClusterer))
