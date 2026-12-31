;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.macro-semantics.sources
  "L2 adapters: the concrete grammar sources and the hive-shape registry.

   Every one is a record over INJECTED effect fns, so the same source runs
   against a stub in a cold test and against the filesystem in a scan. Each
   answers {} rather than throwing — a scan never fails because a dependency
   declared something unreadable."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [hive-dsl.result :as r]
            [hive-shape.parse.semantics :as shape-semantics]
            [hive-carto.cartography.scan.dependency-semantics :as dep-semantics]
            [hive-carto.cartography.scan.macro-semantics.defaults :as defaults]
            [hive-carto.cartography.scan.macro-semantics.infer :as infer]
            [hive-carto.cartography.scan.macro-semantics.ports :as ports]))

(defn read-descriptor
  "Parsed `.hive-project.edn` of `project-dir`, or nil when absent/unreadable."
  [project-dir]
  (r/rescue nil
    (let [file (io/file (str project-dir) ".hive-project.edn")]
      (when (.exists file)
        (edn/read-string (slurp file))))))

(defrecord DeclaredGrammarSource [table]
  ports/IMacroGrammarSource
  (-grammars [_ _ctx]
    (infer/declared->registrations table :declared "hive-carto defaults")))

(defrecord ProjectGrammarSource [read-descriptor-fn]
  ports/IMacroGrammarSource
  (-grammars [_ {:keys [project-dir]}]
    (if-let [table (get-in (read-descriptor-fn project-dir) [:carto :macro-semantics])]
      (infer/declared->registrations table :project ".hive-project.edn")
      {})))

(defrecord KondoLintAsSource [config-files-fn read-config-fn]
  ports/IMacroGrammarSource
  (-grammars [_ {:keys [project-dir]}]
    (reduce (fn [acc config-file]
              (infer/merge-registrations
               acc
               (-> (read-config-fn config-file)
                   :lint-as
                   (infer/lint-as->registrations (str config-file)))))
            {}
            (or (config-files-fn project-dir) []))))

(defrecord DependencyMacroSource []
  ports/IMacroGrammarSource
  (-grammars [_ {:keys [dependency-entries]}]
    (infer/dependency-entries->registrations dependency-entries)))

(defrecord ShapeGrammarRegistry []
  ports/IGrammarRegistry
  (-registered [_ head]
    (shape-semantics/registered head))
  (-install! [_ head semantics]
    (shape-semantics/register! head semantics {:replace? true})))

(defn declared-source
  "Source over hive's own declared grammar table."
  ([] (declared-source defaults/declared-grammars))
  ([table] (->DeclaredGrammarSource table)))

(defn project-source
  "Source over a project's `.hive-project.edn` [:carto :macro-semantics]."
  ([] (project-source read-descriptor))
  ([read-descriptor-fn] (->ProjectGrammarSource read-descriptor-fn)))

(defn kondo-source
  "Source over the clj-kondo `:lint-as` declarations a project's dependencies
   export, local config last (override order)."
  ([] (kondo-source dep-semantics/config-files dep-semantics/read-config))
  ([config-files-fn read-config-fn]
   (->KondoLintAsSource config-files-fn read-config-fn)))

(defn dependency-macro-source
  "Source over the dependency-macro entries the scan already collected."
  []
  (->DependencyMacroSource))

(defn shape-registry
  "The live hive-shape parse registry as an IGrammarRegistry."
  []
  (->ShapeGrammarRegistry))
