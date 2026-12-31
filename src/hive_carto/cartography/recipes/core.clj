;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.recipes.core
  "Recipe registry — mirrors `detectors.core`'s data-driven dispatch shape.

   A *recipe* is a named composable refactoring pipeline:
   `scan → classify → suggest → (optional) review → apply`. Each recipe
   targets a specific code smell (e.g. try/catch → hive-dsl macros).

   M1.3 of the carto graph-native power-up (EPIC 20260430013944-45c4acca):
   replaces the hardcoded `(def ^:private recipes {…})` in
   `cartography.handlers.recipes` with a data-driven registry, so recipes
   can be added by sibling code, EDN files, or memory entries (loader and
   interpreter follow in M1.3-followup leaves).

   ## Entry shape

     {:name        \"try-catch-to-hive-dsl\"      ;; stringy id used by MCP
      :description \"Replace bare try/catch with …\"
      :patterns    [\"…description string…\"]    ;; optional, MCP help-only
      ;; Code-defined recipe (escape hatch — used by builtins):
      :scan-fn     (fn [{:keys [file]}] …)        ;; → vec of hit maps
      ;; OR data-defined recipe (compiled later by an interpreter):
      :match       {…}                            ;; pattern spec
      :rewrite     {…}                            ;; substitution spec
      :guard       {…}                            ;; predicate spec
      :verify      […]                            ;; post-rewrite checks
      :ensure-require [\"some.ns\" :as alias]     ;; optional :require to add
      :exclude-paths  [\"gen/**\" #\"_gen\\.clj$\"]}  ;; optional; files never scanned,
                                                  ;; on top of default-exclude-paths"
  (:require [hive-carto.runtime.ports :as ports]
            [clojure.string :as str]))

;; ============================================================================
;; Registry
;; ============================================================================

(defonce ^:private recipes
  (atom {}))

(defn register!
  "Register (or replace) a recipe under key `k` (keyword or string).

   The entry is normalized:
     - :name defaults to (name k)
     - :description defaults to \"\"
     - :patterns defaults to []

   At least one of :scan-fn (code-defined) or :match (data-defined) MUST
   be present. Returns the normalized entry that was stored."
  [k entry]
  (let [key   (if (keyword? k) k (keyword (str k)))
        name' (or (:name entry) (name key))
        norm  (-> entry
                  (assoc :name name')
                  (update :description (fnil identity ""))
                  (update :patterns (fnil identity [])))]
    (when-not (or (ports/invokable? (:scan-fn norm)) (some? (:match norm)))
      (throw (ex-info "Recipe must supply :scan-fn or :match"
                      {:key key :entry entry})))
    (swap! recipes assoc key norm)
    norm))

(defn unregister!
  "Remove a recipe from the registry (mostly for tests)."
  [k]
  (let [key (if (keyword? k) k (keyword (str k)))]
    (swap! recipes dissoc key)
    nil))

(defn list-recipes
  "Return a sorted vector of {:key :name :description :patterns} for
   every registered recipe. Stable order keyed by :name."
  []
  (->> @recipes
       (map (fn [[k entry]]
              {:key         (name k)
               :name        (:name entry)
               :description (:description entry)
               :patterns    (vec (:patterns entry))}))
       (sort-by :name)
       vec))

(defn get-recipe
  "Look up a recipe entry by key (keyword or string).

   String lookup matches both the keyword form (`:name`) and the recipe's
   `:name` field — recipes registered with stringy MCP names like
   `\"try-catch-to-hive-dsl\"` resolve cleanly."
  [k]
  (cond
    (nil? k)     nil
    (keyword? k) (get @recipes k)
    (string? k)  (or (get @recipes (keyword k))
                     (get @recipes k)
                     (some (fn [[_ v]] (when (= (:name v) k) v)) @recipes))
    :else        nil))

(defn known-keys
  "Set of registered recipe MCP names — used by handlers for help text
   and unknown-recipe error messages."
  []
  (into (sorted-set) (map (comp :name val)) @recipes))

;; ============================================================================
;; Self-exclusion
;; ============================================================================

(def default-exclude-paths
  "Paths every recipe skips: the recipe pipeline's own source. A recipe run
   over the codebase that hosts it would otherwise rewrite its own scanner and
   templates (the 2026-05-05 batch rewrote try_catch.clj, the source of
   try-catch-to-hive-dsl, through itself)."
  #{"hive_carto/cartography/recipes/**"})

(defn- glob->regex
  "`**` spans directories, `*` stays inside one; everything else is literal.
   The pattern may match anywhere in the path."
  [glob]
  (re-pattern
   (->> (re-seq #"\*\*|\*|[^*]+" glob)
        (map (fn [tok]
               (case tok
                 "**" ".*"
                 "*"  "[^/]*"
                 (java.util.regex.Pattern/quote tok))))
        (apply str))))

(defn- canonical-path
  "`file`'s canonical absolute path with `/` separators, or its own text when
   it does not resolve."
  [file]
  (-> (try (.getCanonicalPath (java.io.File. (str file)))
           (catch java.io.IOException _unresolvable (str file)))
      (.replace \\ \/)))

(defn excluded-path?
  "True when `file` matches one of `patterns`: a regex, a glob (holds `*`), or
   a plain fragment found anywhere in the canonical path. nil file -> false."
  [file patterns]
  (boolean
   (when file
     (let [path (canonical-path file)]
       (some (fn [p]
               (cond
                 (instance? java.util.regex.Pattern p) (re-find p path)
                 (str/includes? (str p) "*")           (re-find (glob->regex (str p)) path)
                 :else                                 (str/includes? path (str p))))
             patterns)))))

(defn exclude-paths-of
  "The recipe's own `:exclude-paths` plus `default-exclude-paths`."
  [entry]
  (into default-exclude-paths (:exclude-paths entry)))

;; ============================================================================
;; Run dispatch
;; ============================================================================

(defn run-recipe
  "Invoke a registered recipe against `params` (which must include at
   minimum `:file`).

   - A `:file` matching the recipe's `exclude-paths-of` (its own
     `:exclude-paths` plus `default-exclude-paths`) is not scanned: the
     answer is `[]`, before either scanner runs.
   - Code-defined recipes (`:scan-fn`) → call the fn directly.
   - Data-defined recipes (`:match`)   → dispatch to the
     `recipes.data-scan/scan-file` interpreter (M1.3-followup).

   Throws `ex-info` `{:type ::unknown-recipe}` when the key is not
   registered, and `{:type ::malformed}` when the entry carries
   neither `:scan-fn` nor `:match`."
  [k params]
  (if-let [entry (get-recipe k)]
    (cond
      (excluded-path? (:file params) (exclude-paths-of entry))
      (with-meta [] {:excluded (:file params)})

      (ports/invokable? (:scan-fn entry))
      ((:scan-fn entry) params)

      (some? (:match entry))
      (let [scan-file-fn (requiring-resolve
                          'hive-carto.cartography.recipes.data-scan/scan-file)]
        (scan-file-fn entry params))

      :else
      (throw (ex-info "Recipe has neither :scan-fn nor :match"
                      {:type ::malformed :key k})))
    (throw (ex-info (str "Unknown recipe: " k)
                    {:type      ::unknown-recipe
                     :key       k
                     :available (vec (known-keys))}))))

;; ============================================================================
;; Test/REPL utilities
;; ============================================================================

(defn ^:no-doc reset-registry!
  "Wipe the recipe registry. Test-only."
  []
  (reset! recipes {})
  nil)
