;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.candidate.mallify.static.resolve
  "Resolution of a call head symbol to the qualified name it denotes.

   A head resolves against the file's ns declaration — parsed by hive-shape,
   which owns that vocabulary — and is admitted only when the resulting qn
   names a function the projection indexed. An unresolvable head contributes
   no fact: a miss, never a false edge.

   The seam is a protocol because the carto KG already holds RESOLVED call
   edges and can answer the same question from the graph rather than from
   syntax."
  (:require [hive-shape.parse.forms :as shape-forms]
            [malli.core :as m]
            [hive-carto.cartography.ns-context :as nsctx]))

(defprotocol ICalleeResolver
  (-callee [this head]
    "The qualified name symbol `head` denotes, or nil when it names nothing
     the resolver knows."))

(defn ns-context
  "`{:ns-name str :aliases {alias ns} :refers {sym ns}}` for `source`.

   Delegates to cartography.ns-context — ONE builder for this shape; see that
   namespace for the contract."
  [source]
  (nsctx/ns-context source))

(defn- admit
  [defined qn-str]
  (when (contains? defined qn-str) (symbol qn-str)))

(defrecord SourceResolver [ns-name aliases refers defined]
  ICalleeResolver
  (-callee [_ head]
    (let [nm (name head)]
      (if-let [al (namespace head)]
        (admit defined (str (get aliases al al) "/" nm))
        (or (admit defined (str ns-name "/" nm))
            (when-let [rns (get refers nm)]
              (admit defined (str rns "/" nm))))))))

(defn source-resolver
  "Resolver for a file whose ns declaration is in `source`, admitting only qns
   present in `defined` (a set of qualified-name strings)."
  [source defined]
  (let [{:keys [ns-name aliases refers]} (ns-context source)]
    (->SourceResolver ns-name aliases refers (set defined))))

(defn local-resolver
  "Resolver knowing only `ns-sym`'s own defs — no aliases, no refers.

   A bare head resolves within the namespace; a qualified head resolves only
   when written out in full. Used when no ns declaration is available, so a
   qualified head can never bind to a same-named local def."
  [ns-sym defined]
  (->SourceResolver (str ns-sym) {} {} (set defined)))

(defn callee
  "`(-callee resolver head)` for a symbol head, nil for anything else or when
   no resolver is supplied."
  [resolver head]
  (when (and resolver (symbol? head))
    (-callee resolver head)))

(m/=> ns-context      [:=> [:cat [:maybe :string]] :map])
(m/=> source-resolver [:=> [:cat [:maybe :string] [:maybe [:sequential :string]]] :any])
