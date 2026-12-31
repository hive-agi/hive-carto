;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.config
  "Typed config for the carto_* MCP read-path tools (`carto_editing.queries`).

   Centralizes the env-knobs the queries namespace previously read inline via
   raw `System/getenv` calls:

     1. `HIVE_CARTO_TOOL_BUDGET_MS` — wall-clock budget for one carto_* tool call.
     2. `HIVE_ROOT`                 — absolute path to the hive monorepo
                                      (used for project-id -> directory fallback
                                      when hive-mcp.project.tree is not loaded).

   Resolution priority (highest -> lowest, mirrors
   hive-carto.cartography.config + hive-knowledge.memory.config):

     caller-overrides > hive-mcp config-file > env var > defconfig :default

   The hive-mcp config-file overlay reads `~/.config/hive-mcp/config.edn` under
   `:cartography.*` (the kanban-mandated section). This keeps the env-var knob
   for ops / shell-time AND the config-file knob for per-host declarative
   overrides. Tests inject `:overrides-fn (constantly {})` to skip the
   hive-mcp coupling.

   Env contract:
     HIVE_CARTO_TOOL_BUDGET_MS  — int millis; per-tool wall-clock budget
                                   default: 60000
     HIVE_ROOT                  — absolute path; fallback monorepo root when
                                   hive-mcp.project.tree is not on classpath
                                   default: <user.home>/PP/hive

   Config-file overlay (cartography.*):
     :cartography.tool-budget-ms  — int override
     :cartography.hive-root       — string override"
  (:require [hive-carto.resolve :as lazy]
            [hive-di.core :refer [defconfig env]]))

(def ^:private default-hive-root
  (str (System/getProperty "user.home") "/PP/hive"))

(defconfig CartoEditingConfig
  :tool-budget-ms (env "HIVE_CARTO_TOOL_BUDGET_MS"
                       :default 60000
                       :type    :int
                       :doc     "Hard wall-clock budget (ms) for one carto_* MCP tool invocation.")
  :hive-root      (env "HIVE_ROOT"
                       :default default-hive-root
                       :type    :string
                       :doc     "Absolute path to the hive monorepo root. Used as fallback project-dir when hive-mcp.project.tree is not on the classpath."))

;; =============================================================================
;; hive-mcp config-file overlay (DIP-clean: lazy resolve, tests stub it out)
;; =============================================================================

;; Was `(r/guard Exception ...)`, which lets NoClassDefFoundError through —
;; the optional-hive-mcp case this resolve exists to absorb.
(def ^:private try-resolve #'lazy/try-resolve)
(defn- not-blank [s] (when (and (some? s) (not (and (string? s) (= "" s)))) s))

(defn- hive-mcp-get-config [dotted-key]
  (when-let [get-val (try-resolve 'hive-mcp.config.core/get-config-value)]
    (not-blank (get-val dotted-key))))

(defn hive-mcp-overrides
  "Build overrides from `~/.config/hive-mcp/config.edn` under :cartography.*.
   Single seam where hive-mcp coupling enters this module. Tests inject
   `(constantly {})` to bypass."
  []
  (cond-> {}
    (some? (hive-mcp-get-config "cartography.tool-budget-ms"))
    (assoc :tool-budget-ms (hive-mcp-get-config "cartography.tool-budget-ms"))

    (some? (hive-mcp-get-config "cartography.hive-root"))
    (assoc :hive-root (hive-mcp-get-config "cartography.hive-root"))))

(defn resolve-carto-editing-config
  "Resolve CartoEditingConfig. Returns hive-dsl Result.

   Priority: caller-overrides > hive-mcp config-file > env > :default.

   Opts: :caller-overrides (default {}), :overrides-fn (default
         `hive-mcp-overrides`), :env-fn (default System/getenv).
   Type mismatch / disallowed enum -> :err (no nil-mask)."
  ([] (resolve-carto-editing-config {}))
  ([{:keys [caller-overrides overrides-fn env-fn]
     :or   {caller-overrides {} overrides-fn hive-mcp-overrides}}]
   (let [overrides     (merge (overrides-fn) caller-overrides)
         resolver-opts (cond-> {} env-fn (assoc :env-fn env-fn))]
     (resolve-CartoEditingConfig overrides resolver-opts))))

;; =============================================================================
;; Convenience accessors — pure helpers callers use without dealing with Result
;; =============================================================================

(defn tool-budget-ms
  "Resolve the per-tool wall-clock budget in milliseconds. Falls back to 60000
   on resolution failure (e.g. hive-mcp not on classpath)."
  []
  (let [r (resolve-carto-editing-config)]
    (if (:ok r)
      (long (:tool-budget-ms (:ok r)))
      60000)))

(defn hive-root
  "Resolve the absolute monorepo root path. Falls back to
   <user.home>/PP/hive on resolution failure."
  []
  (let [r (resolve-carto-editing-config)]
    (if (:ok r)
      (:hive-root (:ok r))
      default-hive-root)))

(defn pmap-opts
  "Bounded-pmap option map for carto enrichment / name-resolution paths.
   Shape matches hive-weave.parallel/bounded-pmap. Concurrency + per-item
   timeout are pinned to safe defaults; wall-clock budget is sourced from
   tool-budget-ms so a single MCP call can never block longer than the
   configured tool budget."
  []
  {:concurrency 4
   :timeout-ms  (max 1000 (long (/ (tool-budget-ms) 4)))
   :fallback    nil})

(defn snippet-cache-ttl-ms
  "TTL for the carto snippet cache, in milliseconds. Default 60s — short
   enough that on-disk edits propagate quickly, long enough that bursts of
   reads on the same file collapse to one KG query."
  []
  60000)

(defn snippet-query-budget-ms
  "Per-call deadline for snippet-cache warming queries. Capped at half the
   tool wall-clock budget so a single warming op cannot starve the rest
   of the carto tool."
  []
  (max 500 (long (/ (tool-budget-ms) 2))))

(defn enrich-budget-ms
  "Wall-clock budget for the enrichment phase of a carto read-path call.
   Capped at the tool budget; enrichment is the dominant cost so it gets
   the full budget by default."
  []
  (tool-budget-ms))

(defn preview-variant
  "Default preview-variant kw for write-form dry-runs. Reads
   HIVE_CARTO_PREVIEW_VARIANT env var; falls back to :minimal. Per-call
   :preview-variant param overrides this at the handler boundary."
  []
  (let [v (System/getenv "HIVE_CARTO_PREVIEW_VARIANT")]
    (if (and v (not= "" v))
      (keyword v)
      :minimal)))
