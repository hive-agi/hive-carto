;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.datalog-carto
  "MCP verb adapter: carto `datalog` / `q` — read-only Datalog over the
   :carto codebase-graph slot (Datalevin).

   SRP: this ns does param-routing ONLY (MCP params <-> the plain query
   fn). The parse / read-only mutating-form? gate / result cap live in the
   shared runner; the slot-targeting + as-of-drop live in
   `cartography.query.datalog`. Keeping MCP-shape concerns out of the query
   ns is the ISP boundary."
  (:require [hive-carto.cartography.handlers.common :refer [text-result error-result]]
            [hive-carto.cartography.query.datalog :as cq]))

(defn handle-carto-datalog
  "Read-only Datalog over the :carto slot (the codebase graph).

   Params (kebab or snake; the MCP `code` bridge forwards :query, so the
   query source is accepted under any of them):
     :datalog | :datalog_query | :query   EDN string / vector / map (required)
     :inputs                               optional extra Datalog inputs
     :limit                                optional result cap (default 1000)
     :scope                                optional project-id/scope string —
       when present, in-scope constraints are appended to the query so results
       are limited to that scope (see cq/query-carto-datalog). Absent by
       default: the datalog verb is exempt from cwd scope-enrichment, so the
       whole cross-project :carto graph is queried unless a scope is passed.

   `as-of` / `as_of` are REJECTED — the :carto slot is non-temporal; use
   kg/datalog for bitemporal queries. Mutating syntax (:db/add, :db/retract,
   :db.fn/*) is rejected by the shared read-only gate."
  [{:keys [datalog datalog_query query inputs as-of as_of limit scope]}]
  (if (or as-of as_of)
    (error-result
     (str "as-of is unsupported on carto datalog (the :carto slot is "
          "non-temporal). Use kg/datalog for bitemporal (as-of) queries."))
    (let [r (cq/query-carto-datalog {:datalog (or datalog datalog_query query)
                                     :inputs  inputs
                                     :limit   limit
                                     :scope   scope})]
      (if (:success r)
        (text-result (update r :results cq/json-faithful-results))
        (error-result (:error r))))))

(defn handle-carto-q
  "Alias for the `q` short verb — delegates to handle-carto-datalog via the
   var (live-reload safe; no captured fn value)."
  [params]
  (handle-carto-datalog params))
