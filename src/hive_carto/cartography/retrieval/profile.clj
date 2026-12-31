;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.retrieval.profile
  "EmbedderProfile registry — the DIP swap point for the retrieval planner.

   A profile is DATA: the empirically-measured behaviour of one embedding
   provider (see empirical an earlier design decision). Swapping the
   provider means registering a new profile and pointing the default at it;
   the planner and every tool above it are unchanged (OCP/LSP).

   `qwen3-4b-profile` numbers are measured, not guessed — threshold 0.45,
   L2-normalized output, no instruct prefix. See the memory for the run."
  (:require [malli.core :as m]
            [hive-carto.cartography.retrieval.schema :as schema]))

(def qwen3-4b-profile
  {:id                     :ollama-qwen3-4b
   :dim                    2560
   :normalized?            true
   :wants-instruct-prefix? false
   :thresholds             {:bare-symbol      0.42
                            :code-tokens      0.45
                            :natural-language 0.45
                            :phrase           0.45}
   :default-threshold      0.45
   :default-top-k          10
   :over-fetch-factor      3})

(defonce ^:private registry (atom {}))
(defonce ^:private default-id (atom nil))

(defn valid?
  "True when `p` conforms to schema/EmbedderProfile."
  [p]
  (m/validate schema/EmbedderProfile p))

(defn register!
  "Register (or replace) an EmbedderProfile. Throws on a schema-invalid profile
   — never silently store a malformed profile. Returns the profile id."
  [p]
  (when-not (valid? p)
    (throw (ex-info "invalid EmbedderProfile"
                    {:error   :carto.retrieval/invalid-profile
                     :explain (m/explain schema/EmbedderProfile p)})))
  (swap! registry assoc (:id p) p)
  (:id p))

(defn set-default!
  "Point the default profile at a registered id. Throws if unregistered."
  [id]
  (when-not (contains? @registry id)
    (throw (ex-info "unregistered profile" {:error :carto.retrieval/unknown-profile :id id})))
  (reset! default-id id))

(defn profile
  "Fetch a registered profile by id (nil if absent)."
  [id]
  (get @registry id))

(defn default-profile
  "The current default EmbedderProfile."
  []
  (get @registry @default-id))

(defn install-defaults!
  "Idempotently register the built-in qwen3-4b profile and make it default."
  []
  (register! qwen3-4b-profile)
  (reset! default-id (:id qwen3-4b-profile))
  (default-profile))

(install-defaults!)
