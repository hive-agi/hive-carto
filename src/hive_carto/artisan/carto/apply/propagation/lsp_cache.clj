;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.apply.propagation.lsp-cache
  "Collect: the LSP sidecar's CACHED project analysis, read stale-ok.

   Nothing here can start an analysis run. `read-cached-analysis` is pure over
   injected collaborators; `cached-lsp-data` wires the real ones, resolved
   softly so carto does not depend on lsp-mcp. The propagation façade reads
   through its `*lsp-data-reader*` seam, whose default is this reader."
  (:require [hive-carto.artisan.carto.apply.propagation.common :as common]
            [hive-carto.cartography.config :as carto-config]
            [hive-dsl.result :refer [rescue]]
            [malli.core :as m]))

(defn read-cached-analysis
  "Project the sidecar's cached analysis for `pid` to {:var-defs :call-graph},
   or nil. Pure over its collaborators, so it is testable with stubs:

     :project-dir    (fn [pid] -> abs root | nil)
     :project-id-for (fn [root] -> sidecar project id | nil)
     :read-analysis  (fn [sidecar-id opts] -> cached dump | nil)
     :extract-vd     (fn [raw] -> var-defs)     ; monolithic-dump shape only
     :extract-cg     (fn [raw] -> call-graph)   ; monolithic-dump shape only

   `read-analysis` is always asked with {:ignore-staleness true}: a stale
   cached view is acceptable, a dump is not. Nothing here can start one."
  [{:keys [project-dir project-id-for read-analysis extract-vd extract-cg]} pid]
  (let [root       (when (and pid project-dir) (project-dir pid))
        sidecar-id (when (and root project-id-for) (project-id-for root))
        dump       (when (and sidecar-id read-analysis)
                     (read-analysis sidecar-id {:ignore-staleness true}))]
    (when (map? dump)
      (if (:pre-extracted dump)
        {:var-defs   (or (:var-defs dump) [])
         :call-graph (or (:call-graph dump) [])}
        (let [raw (:analysis dump dump)]
          {:var-defs   (if extract-vd (extract-vd raw) [])
           :call-graph (if extract-cg (extract-cg raw) [])})))))

(defn cached-lsp-data
  "The LAST project analysis the LSP sidecar wrote for `pid`, read stale-ok:
   {:var-defs [...] :call-graph [...]}, or nil when none is cached.

   NEVER triggers an analysis. `hive-knowledge.lsp-inference.core/resolve-lsp-data`
   goes through `lsp-mcp.analysis/analyze-project!`, whose cache check misses
   on every write (the file just changed), so it queued a FULL clojure-lsp dump
   of the project and blocked up to 300 s per changed fn while holding the
   file's projection lock. Propagation is best-effort and the periodic scan
   reconciles, so a stale cached view is the right answer here.

   lsp-mcp is resolved softly (requiring-resolve): carto does not depend on it."
  [pid]
  (rescue nil
    (read-cached-analysis
     {:project-dir    carto-config/scope->project-dir
      :project-id-for (common/resolve-fn 'lsp-mcp.cache/project-id-for)
      :read-analysis  (common/resolve-fn 'lsp-mcp.cache/read-analysis)
      :extract-vd     (common/resolve-fn 'lsp-mcp.analysis/extract-var-definitions)
      :extract-cg     (common/resolve-fn 'lsp-mcp.analysis/extract-call-graph)}
     pid)))

(def ^:private Port
  [:fn {:gen/return (constantly nil)} ifn?])

(def LspData
  "The cached project analysis, projected."
  [:map [:var-defs [:sequential :any]] [:call-graph [:sequential :any]]])

(def Collaborators
  [:map
   [:project-dir {:optional true} [:maybe Port]]
   [:project-id-for {:optional true} [:maybe Port]]
   [:read-analysis {:optional true} [:maybe Port]]
   [:extract-vd {:optional true} [:maybe Port]]
   [:extract-cg {:optional true} [:maybe Port]]])

(m/=> read-cached-analysis [:=> [:cat Collaborators :any] [:maybe LspData]])

(m/=> cached-lsp-data [:=> [:cat :any] [:maybe LspData]])
