;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.formulas.all
  "Formula subsystem load hub. Requiring this ns forces the side-effecting
   registrations that the rule-chain needs at runtime:
     - edges-fns (formulas.edges)
     - rewrite strategies (formulas.rewrites)
     - built-in smell->formula rules + bind-fns (formulas.binds)
   Mirrors detectors.all: Clojure does not load a namespace it cannot see
   referenced, so without this hub `rules/select` would fold an empty chain.
   The MCP handler requires this for its side effects only; it has no API."
  (:require [hive-carto.cartography.formulas.edges]
            [hive-carto.cartography.formulas.binds]
            [hive-carto.cartography.formulas.rewrites]
            [hive-carto.cartography.formulas.complexity]))
