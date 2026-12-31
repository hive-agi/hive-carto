;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.retrieval.schema
  "Malli value-object schemas for the carto retrieval query-planner — the
   bottom (types) layer of the retrieval bounded context.

   Vocabulary (DDD):
     QueryKind       — the shape of a query string.
     EmbedderProfile — empirically-derived behavioural facts about an embedding
                       provider (dim, normalization, thresholds, top-k). One
                       provider == one profile (DIP swap point).
     QueryRequest    — what a caller asks for.
     QueryPlan       — the planned execution (pure data), the planner's output.

   The schemas are the single source: they drive m/=> contracts on the pure
   planner fns AND the hive-schemas.test property/mutation facets, so tightening
   a schema tightens the tests with no hand-written generator.")

(def QueryKind
  [:enum :bare-symbol :code-tokens :natural-language :phrase])

(def EmbedderProfile
  [:map {:closed true}
   [:id                     :keyword]
   [:dim                    [:int {:min 1}]]
   [:normalized?            :boolean]
   [:wants-instruct-prefix? :boolean]
   [:thresholds             [:map-of QueryKind [:double {:min 0.0 :max 1.0}]]]
   [:default-threshold      [:double {:min 0.0 :max 1.0}]]
   [:default-top-k          [:int {:min 1}]]
   [:over-fetch-factor      [:int {:min 1 :max 10}]]])

(def QueryRequest
  [:map {:closed false}
   [:text        [:string {:min 1}]]
   [:limit        {:optional true} [:maybe [:or [:int {:min 1}] :string]]]
   [:type         {:optional true} [:maybe :string]]
   [:project-ids  {:optional true} [:maybe [:sequential [:maybe :string]]]]
   [:exclude-tags {:optional true} [:maybe [:sequential [:maybe :string]]]]])

(def QueryPlan
  [:map {:closed true}
   [:kind          QueryKind]
   [:original-text :string]
   [:shaped-text   [:string {:min 1}]]
   [:threshold     [:double {:min 0.0 :max 1.0}]]
   [:top-k         [:int {:min 1}]]
   [:fetch-k       [:int {:min 1}]]
   [:profile-id    :keyword]])

(def schemas
  "Declarative {schema-key malli-form} bundle — registrable into the shared
   hive-spi core-op registry when a retrieval MCP surface is wired."
  {:carto.retrieval/query-kind       QueryKind
   :carto.retrieval/embedder-profile EmbedderProfile
   :carto.retrieval/query-request    QueryRequest
   :carto.retrieval/query-plan       QueryPlan})
