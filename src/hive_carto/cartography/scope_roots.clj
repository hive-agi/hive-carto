;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scope-roots
  "HIGH-durability scope resolution (CWF-2, design 20261217161513-1c5b1c7b item 1).

   A scan resolves its scope to {:project-id :project-dir} once; the answer
   only changes when the project's configuration changes. This namespace keeps
   that answer, keyed by a hash of the project's config files, so:

   - `cached-scan-scope` resolves a raw scope once per config hash;
   - `seed!` records project-id -> project-dir, which `config/scope->project-dir`
     consults before any project-tree lookup, so a KG pass that asks for the
     root of the project it is projecting (the embed leg's path anchor does)
     is answered from memory;
   - `*tree-repair?*` false, bound around a KG pass, forbids the forced
     workspace project-tree rescan on a miss: resolution falls through to its
     declared fallback and the miss is counted (`misses`) instead of walking
     the whole workspace inside the pass (the CWF-0 359-460 s tail).

   Source edits are LOW durability and never revalidate these entries; only a
   change to a config file (stat: size and mtime) does."
  (:require [clojure.string :as str]))

(def config-files
  "Project files whose change invalidates the HIGH-durability prep."
  [".hive-project.edn" "deps.edn" "bb.edn" "project.clj" ".lsp/config.edn"])

(def ^:dynamic *tree-repair?*
  "When false, scope resolution must not run the forced project-tree rescan.
   Bound false for the extent of a KG pass."
  true)

(defonce ^:private roots (atom {}))

(defonce ^:private scan-scopes (atom {}))

(defonce ^:private miss-count (atom 0))

(def ^:dynamic *pass-misses*
  "nil, or the atom counting the declined repairs of ONE pass. Bound for the
   extent of a KG pass (`with-pass-misses`), so concurrent passes never
   attribute each other's misses. The pass's parallel legs convey it with
   their bindings (`bound-fn*`)."
  nil)

(defn config-hash
  "Hash of the config files under `dir`: name, size and mtime of each. A file
   that is absent contributes [name 0 0]."
  [dir]
  (when (and (string? dir) (not (str/blank? dir)))
    (hash (mapv (fn [n]
                  (let [f (java.io.File. ^String dir ^String n)]
                    [n (.length f) (.lastModified f)]))
                config-files))))

(defn- valid-entry [cache k]
  (when-let [{:keys [dir] :as e} (get @cache k)]
    (if (= (:config-hash e) (config-hash dir))
      e
      (do (swap! cache dissoc k) nil))))

(defn seed!
  "Record `dir` as the on-disk root of `project-id`. Returns `dir`."
  [project-id dir]
  (when (and (some? project-id) (string? dir) (not (str/blank? dir)))
    (swap! roots assoc (str project-id) {:dir dir :config-hash (config-hash dir)}))
  dir)

(defn known-dir
  "The seeded root of `project-id` while its config is unchanged, else nil.

   The seed is process-global and last-writer-wins, so
   `config/scope->project-dir` consults it only AFTER the pwd project, the
   project tree and the index: one scan of a duplicate-id clone given by
   path must never reroute what those answer. Inside a KG pass it answers
   where the forbidden project-tree walk would have run."
  [project-id]
  (when (some? project-id)
    (:dir (valid-entry roots (str project-id)))))

(defn cached-scan-scope
  "(resolve-fn scope) once per raw `scope` and project config hash. The
   answer's project-id is seeded with its project-dir. A nil or blank scope
   (resolved from the working directory) is never cached."
  [scope resolve-fn]
  (if (or (nil? scope) (and (string? scope) (str/blank? scope)))
    (resolve-fn scope)
    (let [k (str scope)]
      (or (:scan-scope (valid-entry scan-scopes k))
          (let [{:keys [project-id project-dir] :as resolved} (resolve-fn scope)]
            (when (string? project-dir)
              (seed! project-id project-dir)
              (swap! scan-scopes assoc k {:dir project-dir
                                          :config-hash (config-hash project-dir)
                                          :scan-scope resolved}))
            resolved)))))

(defn note-miss!
  "Count a resolution that would have walked the workspace tree but did not:
   in the process total and in the pass's own counter when one is bound."
  []
  (when-let [pass *pass-misses*] (swap! pass inc))
  (swap! miss-count inc))

(defn misses
  "How many resolutions skipped the tree repair since the last reset."
  []
  @miss-count)

(defn in-kg-pass*
  "Call (f misses) with the tree repair forbidden (`*tree-repair?*` false)
   and a fresh per-pass miss counter bound; MISSES is a thunk answering this
   pass's count, whatever other passes run meanwhile. Returns (f misses)."
  [f]
  (let [pass (atom 0)]
    (binding [*tree-repair?* false
              *pass-misses*  pass]
      (f (fn [] @pass)))))

(defn reset-for-test! []
  (reset! roots {})
  (reset! scan-scopes {})
  (reset! miss-count 0))
