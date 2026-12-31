;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.api.scope
  "Scope defaulting for the REPL-first carto api.

   SRP: one reason to change — how a bare REPL call resolves its scope.
   Delegates to config/resolve-scope-or-pwd (HCR walk-up from the JVM's
   working dir; lazy hive-mcp, zero compile-time coupling), so the api fns
   can be called with no :scope and still target the right project."
  (:require [hive-carto.cartography.config :as config]))

(defn default-scope
  "Resolve the effective carto scope. An explicit `hint` (project-id or abs
   path) wins verbatim; otherwise walk parent dirs of the JVM cwd to the
   nearest .hive-project.edn, falling back to the default project-id."
  ([] (default-scope nil))
  ([hint] (config/resolve-scope-or-pwd hint)))
