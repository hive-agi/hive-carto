;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.apply.interceptors.chain
  "Public form-level navigation built on the same bridge surface the
   interceptor chain uses.

   These helpers are the non-interceptor entry points into the carto KG —
   callers (cartography/tools MCP, composites) use them to resolve a
   qualified name to a source location and pull its content + edges without
   triggering a full :file/read event.

   Split out of interceptors.clj so the façade keeps just the four
   interceptor factory fns."
  (:require [hive-carto.carto-editing.bridges :as bridges]
            [hive-carto.carto-editing.config :as cfg]
            [hive-carto.carto-editing.enrichment :as enrich]
            [hive-shape.parse.anchor :as anchor]
            [hive-carto.carto-editing.write-diff :as wdiff]
            [hive-carto.artisan.carto.read.edge-helpers :as ehelp]
            [hive-carto.structural :as structural]
            [malli.core :as m]))

(defn resolve-form-location
  "Resolve a qualified fn-name to its source location via the carto KG.

   Public wrapper over the private resolver used on the write path.
   Returns {:file str :line int :col int :form-text str :entry-id str}
   or nil when the qn is not indexed."
  [qn project-id]
  (wdiff/resolve-fn-name-to-location qn project-id))

(def FormLocation
  "Where a qn's form lives. Leaf (edn) locations also carry `:leaf?` and the
   inline-patch target line/col; a semantic entry may have no file on disk."
  [:map
   [:file [:maybe :string]]
   [:line :int]
   [:col :int]
   [:form-text [:maybe :string]]
   [:entry-id {:optional true} :any]])

(def ProjectId
  "A scope id or an absolute project path; nil means cross-project."
  [:maybe :string])

(m/=> resolve-form-location [:=> [:cat :string ProjectId] [:maybe FormLocation]])

(defn resolve-form-location*
  "Diagnostic resolver: returns `{:resolved/loc map}` on hit or
   `{:resolved/miss kw :resolved/data map}` on miss, with a typed reason.

   Used by KGLocator and read-form to surface specific cause to the caller
   instead of opaque \"could not resolve qn\". See
   `hive-carto.carto-editing.write-diff/resolve-fn-name-to-location*`
   for the miss-tag taxonomy."
  [qn project-id]
  (wdiff/resolve-fn-name-to-location* qn project-id))

(m/=> resolve-form-location*
  [:=> [:cat :string ProjectId]
   [:or
    [:map [:resolved/loc FormLocation]]
    [:map [:resolved/miss :keyword] [:resolved/data :map]]]])

(defn read-form
  "Form-level navigation: resolves qn to location, extracts form content +
   docstring + callers/callees/implements from the KG, without triggering a
   full file read.

   mode: :auto | :minimal skip neighbor-name resolution (edges return ids);
         :full resolves neighbor names + staleness via bounded-pmap.

   Returns a map with :qn :file :line :col :content :docstring :callers
   :callees :implements :staleness :entry-id — or {:error str :reason kw
   :data map} when the qn cannot be resolved.

   The docstring is read through the hive-carto.structural seam; it is nil
   when no outline can be produced for the file.

   The error payload surfaces the typed `:resolved/*` miss tag from
   write-diff/resolve-fn-name-to-location*, so consumers can distinguish
   `qn-not-indexed` from `file-not-on-disk` without parsing the error
   string."
  [qn project-id mode]
  (let [pid  project-id ;; nil = cross-project (derived from entry)
        diag (wdiff/resolve-fn-name-to-location* qn pid)]
    (if-let [resolved (:resolved/loc diag)]
      (let [{:keys [file line col form-text entry-id]} resolved
            mode'          (if (#{:auto :full :minimal} mode) mode :auto)
            full-mode?     (= mode' :full)
            incoming-by-id (ehelp/batch-get-edges-to   [entry-id] pid)
            outgoing-by-id (ehelp/batch-get-edges-from [entry-id] pid)
            neighbor-ids   (enrich/collect-neighbor-ids [entry-id] incoming-by-id outgoing-by-id)
            pmap-opts      (cfg/pmap-opts)
            name-lookup    (if full-mode?
                             (enrich/resolve-names-bounded neighbor-ids pmap-opts)
                             {})
            edges          (enrich/collect-edges-by-relation
                            entry-id incoming-by-id outgoing-by-id name-lookup)
            entry          (bridges/get-entry entry-id)
            staleness      (when entry (enrich/compute-staleness-score entry))
            docstring      (when file
                             (let [outline    (structural/outline {:file file})
                                   short-name (anchor/->short-name qn)]
                               (some (fn [f]
                                       (when (= (:name f) short-name)
                                         (:docstring f)))
                                     (:forms outline))))]
        (cond-> {:qn         qn
                 :file       file
                 :line       line
                 :col        col
                 :content    form-text
                 :docstring  docstring
                 :callers    (:callers edges)
                 :callees    (:callees edges)
                 :implements (:implements edges)
                 :entry-id   entry-id}
          staleness (assoc :staleness staleness)))
      (let [miss (:resolved/miss diag)
            data (:resolved/data diag)
            hint (:hint data)]
        {:error  (str "Could not resolve qn: " qn
                      (when miss (str " — " (name miss)))
                      (when hint (str " (" hint ")")))
         :reason miss
         :data   data}))))

(m/=> read-form
  [:=> [:cat :string ProjectId :any]
   [:or
    [:map [:qn :string] [:file [:maybe :string]] [:line :int] [:col :int]
     [:content [:maybe :string]] [:docstring [:maybe :string]]
     [:callers :any] [:callees :any] [:implements :any] [:entry-id :any]
     [:staleness {:optional true} :any]]
    [:map [:error :string] [:reason [:maybe :keyword]] [:data [:maybe :map]]]]])
