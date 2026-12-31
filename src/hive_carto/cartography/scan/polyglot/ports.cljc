;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.polyglot.ports
  "DIP port for the polyglot scan surface. carto names this protocol; it never
   names a provider.

   Host-free `.cljc`: the protocol and its two predicates carry no interop, so
   an implementation may live on any host carto's pure core runs on."
  (:require [malli.core :as m]))

(defprotocol IPolyglotAnalyzer
  "An external code-intelligence engine that enumerates definitions and
   relations for sources carto's Clojure reader cannot parse.

   Implementations own every provider detail; the scan pipeline sees only
   normalized rows plus a row-spec describing how to read them."
  (-provider-id [this]
    "Keyword naming this provider, e.g. :cbm.")
  (-available? [this]
    "True when the engine can be reached on this host.")
  (-row-spec [this]
    "Provider shape AS DATA:
     {:node {:name k :qn k :file k :line k :end-line k :exported k :test k
             :doc k :label k :signature k? :return-type k? :parent k?}
      :edge {:from k :to k :line k :confidence k}
      :label->kind {provider-label -> LangForm :kind}
      :default-kind kw}")
  (-ensure-index! [this project-dir opts]
    "Effectful leaf. Makes the engine's index for `project-dir` current.
     -> {:handle str :indexed? bool :nodes int? :edges int?}
      | {:error kw :message str}

     `:nodes` is what the scan checks its own node read against: an engine
     that reports definitions while the node read returns none is a defect in
     the read, and must not be reported as an empty repository.")
  (-nodes [this handle]
    "Definition rows for `handle`, keyed per (-row-spec this). Each row
     carries its provider label under the row-spec's `:label` column.
     -> [{...}] | {:error kw :message str}

     All-or-nothing: a partial definition set silently unresolves every edge
     that touches the missing part, so a failed read is an error, not a
     shorter list.")
  (-edges [this handle]
    "Relation rows for `handle`, each already carrying its normalized `:rel`.
     -> {:rows [{...}] :skipped [{:type str :label str? :rel kw? :reason str}]}
      | {:error kw :message str}

     Partial BY DESIGN, unlike `-nodes`: relations are independent, and the
     engine refuses a read whose result exceeds its row ceiling. A refused
     read is recorded in `:skipped` so the report can name it, and the others
     still land.

     The skip unit is a READ, not a relation: one query may carry several
     relation types anchored on one source label. `:type` is the type-set that
     was asked for, `:label` the anchor it was asked under, and `:rel` is
     present only when the read had narrowed to a single relation."))

(defn analyzer?
  "True when `x` satisfies the polyglot analyzer port."
  [x]
  (satisfies? IPolyglotAnalyzer x))

(defn error?
  "True when a port read returned an error map instead of rows."
  [x]
  (and (map? x) (contains? x :error)))

;; =============================================================================
;; Contracts (malli)
;; =============================================================================

(m/=> analyzer? [:=> [:cat :any] :boolean])

(m/=> error? [:=> [:cat :any] :boolean])
