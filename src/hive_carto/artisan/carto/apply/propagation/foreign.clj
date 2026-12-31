;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.apply.propagation.foreign
  "The foreign-tier arm of the single-file re-index.

   A foreign tier's unit of READING is the module, not the file; this ns runs
   the module re-index restricted to one file's rows, retries an unresolvable
   scope once from the file's own anchor, and reports what the store holds
   for that file.

     Collect   `scan-attempt` (through the injected `scan-fn`), the row count
               (`count-fn`) and the scope's source roots (`roots-fn`)
     Promote   `searched-label`, the status map built in `index-file!`
     Boundary  the injected ports; their defaults are wired here except the
               row count, which the façade supplies (it reads the store
               through the façade's `query-carto-entries` seam)."
  (:require [clojure.string :as str]
            [hive-carto.artisan.carto.apply.propagation.row-scope :as row-scope]
            [hive-carto.artisan.carto.apply.propagation.source-roots :as source-roots]
            [hive-carto.cartography.config :as carto-config]
            [hive-carto.cartography.handlers.foreign-ops :as foreign-ops]
            [hive-carto.cartography.lang.ports :as lang-ports]
            [hive-carto.cartography.search-paths :as search-paths]
            [hive-dsl.result :refer [rescue]]
            [hive-spi.log.ports :as log]
            [hive-carto.artisan.carto.apply.propagation.build-constraint
 :as
 build-constraint]
            [malli.core :as m]))

(defn- scan-attempt
  "Run `scan-fn` over `scope` once -> {:leg LegReport :searched SearchedScope},
   where SearchedScope is {:scope :indexed? [:reason]}."
  [scan-fn scope]
  (let [leg (scan-fn scope)]
    {:leg      leg
     :searched (cond-> {:scope scope :indexed? (boolean (:indexed? leg))}
                 (:reason leg) (assoc :reason (:reason leg)))}))

(defn- file-anchor
  "The absolute directory `file-path`'s own scope resolves from: the root of
   the linked worktree holding it, else its parent directory. nil when
   neither exists."
  [file-path]
  (or (:worktree-dir (carto-config/worktree-of-path file-path))
      (some-> (java.io.File. (str file-path)) .getParentFile .getPath)))

(defn- searched-label
  "One SearchedScope as text: `<scope> (<reason or indexed>)`."
  [{:keys [scope indexed? reason]}]
  (str scope " (" (cond reason (name reason) indexed? "indexed" :else "not indexed") ")"))

(defn index-file!
  "Re-index the foreign sources of `file-path`'s scope, then report what the
   store holds for that one file.

   A foreign tier's unit of READING is not the file: a Go package spans
   several files, so its front end cannot type-check one of them alone. The
   tier therefore reads the whole module; the store WRITE is restricted to
   this one file (`foreign-ops/polyglot-reindex!` with `files`), so a
   one-line edit costs one file's embedding, not the scope's. It is the SAME
   verb every other foreign write runs, so create-file and write-form cannot
   drift into two re-index policies.

   A scope the leg cannot resolve (`:unresolvable-scope`) is retried ONCE
   from the file's own anchor (`file-anchor`), and only when that anchor
   canonicalizes to the same identity key, so the rows land where a read of
   `scope` looks. `:searched` lists every scope tried, in order, with what
   it answered; `:verified?` holds when the store holds rows for this file.

   `:forms-indexed` counts the rows the store holds for THIS file after the
   scan, which is what the caller's next qn operation depends on; the scan's
   own numbers ride along under `:module`. Zero rows is `:ok? true` with a
   `:reason` when no scan would index the file: `:outside-source-roots` (no
   source root of the scope holds it) or `:build-constrained` (a Go file whose
   header carries a build constraint the default build leaves out). Any other
   zero rows inside a root stays an error.

   `scan-fn` (scope -> LegReport), `count-fn` ([file-path project-id] ->
   int, required), `roots-fn` (scope -> [abs-root]) and `source-fn`
   (file-path -> text) are the injection seams.

   Returns the status map shape `index-file-now!` returns."
  [{:keys [tier file-path scope scan-fn count-fn roots-fn source-fn]}]
  (let [project-id (carto-config/resolve-scope-or-pwd scope)
        scan-fn    (or scan-fn #(foreign-ops/polyglot-reindex! % #{file-path}))
        roots-fn   (or roots-fn search-paths/scope->search-paths)
        source-fn  (or source-fn slurp)
        first-try  (scan-attempt scan-fn scope)
        anchor     (when (= :unresolvable-scope (get-in first-try [:leg :reason]))
                     (file-anchor file-path))
        anchor-key (when anchor (carto-config/canonical-project-id anchor))
        retry      (when (and anchor (= (str anchor-key) (str project-id)))
                     (scan-attempt scan-fn anchor))
        searched   (cond-> [(:searched first-try)]
                     (and anchor (nil? retry))
                     (conj {:scope anchor :indexed? false :reason :identity-mismatch
                            :identity anchor-key})
                     retry (conj (:searched retry)))
        leg        (:leg (or retry first-try))
        report     (:report leg)
        rows       (if (:indexed? leg) (count-fn file-path (row-scope/written-scope {:leg leg :project-id project-id})) 0)
        base       {:mode     :foreign-module
                    :file     file-path
                    :scope    project-id
                    :language (lang-ports/language tier)
                    :searched searched}
        unindexed  (str file-path " is on disk; its declarations are NOT"
                        " resolvable by qn.")]
    (log/info "Carto foreign re-scan:" file-path
              "scope" project-id "indexed?" (boolean (:indexed? leg))
              "rows-for-file" rows "searched" (mapv :scope searched))
    (if-not (:indexed? leg)
      (assoc base
             :ok?             false
             :verified?       false
             :forms-indexed   0
             :forms-attempted 0
             :module          (select-keys leg [:strategy :reason :message])
             :error           (str "The foreign scan did not run for scope "
                                   project-id " ("
                                   (name (or (:reason leg) (:strategy leg) :unknown))
                                   "); searched "
                                   (str/join ", " (map searched-label searched))
                                   ". " unindexed))
      (cond-> (assoc base
                     :ok?             (pos? rows)
                     :verified?       (pos? rows)
                     :forms-indexed   rows
                     :forms-attempted (:forms report 0)
                     :module          (select-keys report
                                                   [:provider :providers :files :forms
                                                    :entries :edges-committed
                                                    :edges-dropped :warnings]))
        (zero? rows)
        (as-> m
              (if-let [expected (or (source-roots/outside-answer
                                     file-path (rescue nil (roots-fn (or scope project-id))))
                                    (build-constraint/constrained-answer
                                     file-path (rescue nil (source-fn file-path))))]
                (merge m expected)
                (assoc m :error
                       (str "The scan indexed " (:forms report 0) " form(s) in scope "
                            project-id " but none for " file-path "; searched "
                            (str/join ", " (map searched-label searched))
                            ". " unindexed))))))))

(def ^:private Port
  [:fn {:gen/return (constantly nil)} ifn?])

(def SearchedScope
  [:map [:scope :any] [:indexed? :boolean] [:reason {:optional true} :keyword]])

(def ForeignStatus
  [:map
   [:ok? :boolean]
   [:verified? :boolean]
   [:mode [:= :foreign-module]]
   [:file :any]
   [:scope :any]
   [:language :any]
   [:searched [:vector SearchedScope]]
   [:forms-indexed [:int {:min 0}]]
   [:forms-attempted :int]
   [:module :map]
   [:reason {:optional true} :keyword]
   [:error {:optional true} :string]])

(m/=> index-file! [:=> [:cat [:map [:tier :any] [:file-path :string] [:scope [:maybe :string]]
                              [:count-fn Port]
                              [:scan-fn {:optional true} [:maybe Port]]
                              [:roots-fn {:optional true} [:maybe Port]]
                              [:source-fn {:optional true} [:maybe Port]]]]
                   ForeignStatus])
