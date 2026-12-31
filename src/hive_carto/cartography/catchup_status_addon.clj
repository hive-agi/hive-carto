;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.catchup-status-addon
  "Addon glue — registers the cartography catchup-status provider with
   hive-mcp's `:catchup/status-providers` extension at addon-init time.

   hive-mcp.tools.catchup looks up `:catchup/status-providers` (a map of
   {field-key → (fn [project-id] -> status-map)}), runs every provider
   in parallel inside its bundle wave, and merges the results into the
   catchup response. Without this hook hive-mcp emits no carto-status
   field at all (FOSS-only deployments) — a clean degraded mode.

   Pair with `hive-carto.cartography.catchup-status/get-status`
   which owns the actual readiness logic. This ns only wires the
   provider into the extension registry — DIP: hive-mcp doesn't know
   the extension key OR the provider exists, it just iterates whatever
   the registry hands it."
  (:require [hive-carto.cartography.catchup-status :as carto-status]
            [hive-carto.runtime.ports :as ports]
            [hive-spi.log.ports :as log]))

(defn install!
  "Register the carto-status provider under
   `:catchup/status-providers` with key `:carto-status`. Idempotent —
   re-registering merges, so re-init at REPL is safe.

  Returns the provider map after install."
  []
  (let [existing (or (ports/invoke-or :extension/get {}
                                      :catchup/status-providers)
                     {})
        merged   (assoc existing :carto-status carto-status/get-status)]
    (when (ports/available? :extension/register!)
      (ports/invoke! :extension/register! :catchup/status-providers merged)
      (log/info "carto: registered :catchup/status-providers carto-status provider")
      merged)))

(defn uninstall!
  "Remove only carto's catchup provider, preserving sibling contributions."
  []
  (when (ports/available? :extension/register!)
    (let [existing (or (ports/invoke-or :extension/get {}
                                        :catchup/status-providers)
                       {})
          remaining (dissoc existing :carto-status)]
      (ports/invoke! :extension/register! :catchup/status-providers remaining)
      remaining)))
