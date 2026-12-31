;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.patterns.kinds
  "The engines that answer a named pattern.

   `:structural` runs s-expression templates over the scope's source roots;
   `:detector` delegates to a registered carto detector. Neither engine is
   reimplemented here — the whole point of the library is that a named rule is
   a saved CALL into machinery that already exists.

   `search-scope` is the single definition of \"structural search over a
   scope\": `q/shape` calls it too, so an ad-hoc REPL query and a saved pattern
   cannot resolve source roots differently."
  (:require [clojure.string :as str]
            [hive-carto.cartography.config :as cfg]
            ;; side-effecting hub: without it the detector registry is empty and
            ;; every :detector pattern fails as unknown-detector, so the library
            ;; would work only where something else happened to load it
            [hive-carto.cartography.detectors.all]
            [hive-carto.cartography.detectors.core :as detectors]
            [hive-carto.cartography.patterns.core :as pcore]
            [hive-carto.cartography.search-paths :as sp]
            [hive-carto.cartography.structural-grep :as sgrep]
            [hive-carto.cartography.structural-search :as ssearch]))

;; =============================================================================
;; Shared primitive
;; =============================================================================

(defn search-scope
  "Run structural `pattern` over the source roots of the scope in `opts`.

   `opts` may carry :scope (project-id or path, defaulting to the working
   directory's project), and :paths / :file to narrow the search. Returns the
   raw hit vector from `structural-search/search-files`.

   Throws ex-info {:type ::unresolved-scope} when the scope resolves to no
   searchable path — a silent empty result there reads as \"no offenders\"."
  [pattern opts]
  (let [s (cfg/resolve-scope-or-pwd (:scope opts))
        {:keys [paths error]} (sp/resolve-search-paths (merge {:scope s} opts))]
    (when error
      (throw (ex-info (str "structural search: " error)
                      {:type ::unresolved-scope :scope s :opts opts})))
    ;; expand-paths belongs to structural-GREP (dir -> .clj files); the pattern
    ;; match itself is structural-SEARCH. Different namespaces, same-named entry
    ;; point — do not collapse them.
    (vec (ssearch/search-files {:paths   (sgrep/expand-paths paths)
                                :pattern pattern}))))

(def default-exclude-paths
  "Path fragments whose source DEFINES patterns rather than violating them.

   A pattern literal is a quoted template, so every structural rule matches its
   own definition: `:with-redefs` reported builtin.clj, `:println-debug`
   reported builtin.clj, and the library's first answer was always a false
   positive about itself (an earlier bug report, the same self-exclusion
   the recipe registry needs)."
  #{"/cartography/patterns/"})

(defn self-definition?
  "True when `hit` lands in source that defines patterns, per `exclude` — a set
   of path fragments."
  [hit exclude]
  (let [f (str (:file hit))]
    (boolean (some #(str/includes? f %) exclude))))

;; =============================================================================
;; :structural — s-expression templates over source
;; =============================================================================

(defmethod pcore/run-kind :structural
  [{:keys [key patterns exclude-paths]} opts]
  (when (empty? patterns)
    (throw (ex-info (str "Structural pattern carries no :patterns: " key)
                    {:type ::no-patterns :key key})))
  (let [excluded (into default-exclude-paths exclude-paths)
        raw      (vec (for [p   patterns
                            hit (search-scope p opts)]
                        (assoc hit :pattern key :pattern-form (pr-str p))))
        kept     (vec (remove #(self-definition? % excluded) raw))]
    (with-meta kept
      {:scanned  (count raw)
       :excluded (- (count raw) (count kept))
       :exclude-paths (vec excluded)})))

;; =============================================================================
;; :detector — delegate to a registered carto detector
;; =============================================================================

(defmethod pcore/run-kind :detector
  [{:keys [key detector params]} opts]
  (let [k (or detector (name key))]
    (->> (detectors/run-detector k (merge {:scope (:scope opts)} params opts))
         (mapv #(assoc % :pattern key :detector k)))))
