;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.detectors.all
  "Detector registry hub.

   Loading this namespace forces registration of every bundled detector
   via top-level `core/register!` calls in each sibling ns. Without this
   hub (or some equivalent require-driver), the detector registry stays
   empty even though the implementations ship in the JAR — Clojure does
   not load namespaces it cannot see referenced.

   The authoritative list of bundled detectors is the :require vector
   below — each required namespace registers its detector via top-level
   `core/register!` side effects. At runtime, the `carto_detect_list`
   command (derived from the live registry) enumerates every registered
   detector.

   This ns has no public API of its own. Require it for its side
   effects only — the MCP handler ns
   `hive-carto.cartography.handlers.detectors` does so to guarantee
   `carto_detect_list` returns a populated registry."
  (:require [hive-carto.cartography.detectors.api-bloat]
            [hive-carto.cartography.detectors.churn]
            [hive-carto.cartography.detectors.cycle-detect]
            [hive-carto.cartography.detectors.dead-code]
            [hive-carto.cartography.detectors.dyn-dispatch]
            [hive-carto.cartography.detectors.id-uniqueness]
            [hive-carto.cartography.detectors.http-routes]
            [hive-carto.cartography.detectors.inline-cand]
            [hive-carto.cartography.detectors.literal-resolve]
            [hive-carto.cartography.detectors.move-cand]
            [hive-carto.cartography.detectors.protocol-impl-gap]
            [hive-carto.cartography.detectors.struct-dup]
            [hive-carto.cartography.detectors.cross-dup]
            [hive-carto.cartography.detectors.test-cov]
            [hive-carto.cartography.detectors.keystone]
            [hive-carto.cartography.detectors.purity-taint]
            [hive-carto.cartography.detectors.shape-index]
            [hive-carto.cartography.detectors.workflow]
            [hive-carto.cartography.detectors.orphaned-schema]
            [hive-carto.cartography.detectors.orphaned-comments]
            [hive-carto.cartography.detectors.schema-drift]
            [hive-carto.cartography.detectors.verify-rung]
            [hive-carto.cartography.detectors.case-ladder]
            [hive-carto.cartography.detectors.rationale-in-code]
            [hive-carto.cartography.detectors.portability-frontier]
            [hive-carto.cartography.detectors.complexity]
            [hive-carto.cartography.detectors.body-dup]
            [hive-carto.cartography.detectors.hotspot]
            [hive-carto.cartography.detectors.smell-digest]
            [hive-carto.cartography.detectors.cache-hostile-prompt]
            [hive-carto.cartography.detectors.cross-ns-bare-keys]
            [hive-carto.cartography.detectors.cond-type-dispatch]))
