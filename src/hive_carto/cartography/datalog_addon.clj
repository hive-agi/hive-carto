;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.datalog-addon
  "Addon glue — registers the cartography read-only Datalog handler with
   hive-mcp's `:carto/datalog` extension at addon-init time.

   `hive-knowledge.graph.digest-tools` (the KG supertool) looks up
   `:carto/datalog` at `datalog`-command dispatch time and invokes it,
   degrading gracefully to a `carto datalog unavailable` response when no
   provider is registered (cartography absent). This ns wires the provider
   into the extension registry — DIP: the digest-tools supertool never
   names the cartography namespace."
  (:require [hive-carto.cartography.handlers.datalog :as dl]
            [hive-carto.runtime.ports :as ports]
            [hive-spi.log.ports :as log]))

(defn install!
  "Register `handle-datalog` under `:carto/datalog`. Idempotent —
   last-write-wins, so re-init at the REPL is safe. Returns the key."
  []
  (when (ports/available? :extension/register!)
    (ports/invoke! :extension/register! :carto/datalog dl/handle-datalog)
    (log/info "carto: registered :carto/datalog datalog provider")
    :carto/datalog))
