;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.ctx-schema
  "Malli boundary schema for the Action-Algebra `ctx`
.

   `core/plan` gates the incoming ctx through `validate-ctx` so a malformed ctx
   FAILS LOUD (r/err :ctx/invalid) instead of silently producing a wrong verdict.
   An ABSENT fact is honestly 'cannot prove a violation' (law.clj contract), but
   a MIS-TYPED fact — a vector where a law expects a set, a number where it
   expects a body string — would make a law misread the territory and emit a
   wrong verdict. The schema is OPEN (:closed false): unknown keys (:action,
   :verb, downstream metadata) pass; only the KNOWN territory facts are
   type-checked."
  (:require [hive-dsl.result :as r]
            [malli.core :as m]
            [malli.error :as me]))

(def ^:private qn->set-of-string [:map-of :string [:set :string]])

(def ^:private require-spec
  "Exact libspec needed by a moved form: preserve alias/refer semantics."
  [:map
   [:ns :string]
   [:as {:optional true} :string]
   [:refer {:optional true} [:vector :string]]])

(def ^:private move-target
  "Effect-boundary fact describing whether the destination can receive a form."
  [:map
   [:status [:enum :existing :missing :invalid :same-file]]
   [:file :string]
   [:ns {:optional true} :string]])

(def ^:private require-conflict
  "A destination libspec incompatible with the source form's exact libspec."
  [:map
   [:ns :string]
   [:source require-spec]
   [:target require-spec]])

(def ^:private move-requirements
  "Resolved dependency transfer plan for a move-form Action."
  [:map
   [:status [:enum :resolved :unresolved]]
   [:all [:set :string]]
   [:source-specs [:vector require-spec]]
   [:target-specs [:vector require-spec]]
   [:present-specs [:vector require-spec]]
   [:add-specs [:vector require-spec]]
   [:conflicts [:vector require-conflict]]
   [:missing-source-nses {:optional true} [:set :string]]
   [:unresolved-reason {:optional true} :keyword]])

(def ^:private contract-target
  "Resolved install-contract target: where the satellite goes, and whether the
   subject already speaks for itself."
  [:map
   [:status [:enum :ready :missing-file :already-declared :unresolved]]
   [:file {:optional true} :string]
   [:require {:optional true} [:maybe require-spec]]
   [:existing {:optional true} [:vector :map]]])

(def ctx-schema
  "Open map schema for the resolve-ctx / caller-supplied territory facts. Every
   fact is optional (absence is legal — surfaced via :ctx/missing); when present
   it must carry the documented value shape."
  [:map {:closed false}
   [:pure-core-tier   {:optional true} :int]
   [:effect-set       {:optional true} [:map-of :string [:set :keyword]]]
   [:file-of          {:optional true} [:map-of :string :string]]
   [:source           {:optional true} [:map-of :string :string]]
   [:callers          {:optional true} qn->set-of-string]
   [:proposed         {:optional true} [:map-of :string :string]]
   [:lowered          {:optional true} [:map-of :string :any]]
   [:tier             {:optional true} [:map-of :string :int]]
   [:requires         {:optional true} qn->set-of-string]
   [:move/to-ns       {:optional true} :string]
   [:move/target      {:optional true} move-target]
   [:move/requirements {:optional true} move-requirements]
   [:contract/target  {:optional true} contract-target]
   [:related-memories {:optional true} [:sequential :map]]
   [:ctx/resolved     {:optional true} [:set :keyword]]
   [:ctx/missing      {:optional true} [:set :keyword]]])

(defn valid-ctx?
  "Pure predicate: does `ctx` satisfy ctx-schema?"
  [ctx]
  (m/validate ctx-schema ctx))

(defn validate-ctx
  "Validate `ctx` against ctx-schema.

   (r/ok ctx) when valid; else (r/err :ctx/invalid {:errors <humanized>}). The
   law/plan engine refuses to compute a verdict from a malformed ctx — fail
   loud, never a wrong verdict."
  [ctx]
  (if (valid-ctx? ctx)
    (r/ok ctx)
    (r/err :ctx/invalid {:errors (me/humanize (m/explain ctx-schema ctx))})))

(m/=> valid-ctx? [:=> [:cat :any] :boolean])
(m/=> validate-ctx [:=> [:cat :any]
                    [:or [:map [:ok ctx-schema]]
                     [:map [:error [:= :ctx/invalid]] [:errors :any]]]])
