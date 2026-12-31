;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.collectors
  "L5 Promote (CPPB): build the six :collect-*-fn closures the scan core loop
   (scan.loop/scan-project-core*) consumes, and the SOLE home of the cljel
   semantic-edge fold.

   Both scan roots call `build-collectors`, so the graded dual-tier cljel
   overlay — call edges at confidence 0.9, protocol-impl edges at 0.95, both
   stamped :source-type :cljel-static — is defined exactly once and cannot
   drift between full and incremental scans. Base collectors
   (collect-call/collect-proto/collect-edn) are INJECTED as the scan facade's
   frozen shim vars, so the base tier still routes through the with-redefs
   seams; only the cljel tier is added here.

   Depends only downward: scan.collect (L5), scan.adapters (L6 records),
   scan.ports (L1), macroexpand-overlay. Never requires the scan facade."
  (:require [hive-carto.cartography.scan.collect :as collect]
            [hive-carto.cartography.scan.adapters :as adapters]
            [hive-carto.cartography.scan.alias-edge :as alias-edge]
            [hive-carto.cartography.scan.ports :as ports]
            [hive-carto.cartography.scan.schema-edge :as schema-edge]
            [hive-carto.cartography.macroexpand-overlay :as mxo]
            [hive-carto.cartography.scan.render.collect :as rcollect]
            [hive-carto.cartography.scan.cljel-addon :as cljel-addon]))

(defn grade-cljel
  "Stamp cljel-derived KG edge maps with :source-type :cljel-static and a
   below-LSP `confidence`. The canonical edge id keys on :source-type, so a
   cljel edge keeps a DISTINCT id from any LSP edge for the same pair — both
   tiers survive (dual-tier, mirroring the macroexpand overlay)."
  [confidence edges]
  (mapv #(assoc % :source-type :cljel-static :confidence confidence) edges))

(defn analyze-cljel-edges
  "Run the ACTIVE cljel analysis source (cljel-addon/current-source, default =
   the clojure-elisp analyzer bridge) over `fs-walked-fns` (abs path of any
   fs-walked dialect -> ns string), returning
   {:call-graph [{:caller-ns :caller-fn :callee-ns :callee-fn} ...]
    :proto-graph {:impls [{:impl-ns :impl-name :protocol-ns :protocol-name} ...]}}
   — the LSP-shaped graphs the collectors fold in. Empty graphs when the
   clojure-elisp lib is unavailable (degraded env); never throws."
  [fs-walked-fns]
  (ports/-analyze-cljel (cljel-addon/current-source) fs-walked-fns))

(defn build-collectors
  "Build the {:collect-call-fn :collect-proto-fn :collect-mxo-fn :collect-edn-fn
   :collect-schema-fn :collect-render-fn} closures scan-project-core* consumes,
   plus `:cljel-call-graph` — the ungraded cljel call-graph (LSP-shaped
   [{:caller-ns :caller-fn :callee-ns :callee-fn} ...], or nil when no cljel
   files) — surfaced so an incremental scan can union its qns into the
   external-qn resolution set for cross-file cljel callee resolution.

   `collect-call`/`collect-proto`/`collect-edn` are the INJECTED scan/ base
   collector shims (kept as the with-redefs seams). When `fs-walked-fns` is
   non-empty the cljel analyzer runs ONCE and its graded call (0.9) + proto
   (0.95) tiers are folded into the base tiers via `into`. The call family also
   folds source-derived :def-alias re-export edges for every Clojure scope.
   The protocol family also includes :contains from a protocol header to its
   methods when both indexed endpoints are present in the definitions used for
   containment: `protocol-method-defs` (kondo rows, which carry :defined-by)
   when supplied, else `var-defs`.
   `edn-trees-data` is the pre-parsed EDN tree seq;
   `file-ns` feeds the macroexpand overlay, the attached-schema :has-schema
   collector (SCHEMA-AA-5), AND the hiccup render (:renders) collector — the
   last parses .cljs/.cljc render trees once via rcollect/build-render-collector
   and is a []-yielding no-op for scopes with no hiccup dialect."
  [{:keys [call-graph var-defs protocol-method-defs file-ns fs-walked-fns edn-trees-data
           collect-call collect-proto collect-edn]}]
  (let [containment-defs (or protocol-method-defs var-defs)
        cljel-edges (when (seq fs-walked-fns) (analyze-cljel-edges fs-walked-fns))]
    {:collect-call-fn  (fn [ids]
                         (into (into (collect-call call-graph ids)
                                     (grade-cljel 0.9
                                                  (collect-call (:call-graph cljel-edges) ids)))
                               (alias-edge/collect-def-alias-edges file-ns ids)))
     :collect-proto-fn (fn [ids]
                         (into (into (collect-proto var-defs ids)
                                     (grade-cljel 0.95
                                                  (collect/collect-proto-edges
                                                   (adapters/->PreComputedProtoGraphSource (:proto-graph cljel-edges))
                                                   var-defs ids)))
                               (collect/collect-protocol-method-edges containment-defs ids)))
     :collect-mxo-fn   (fn [ids] (or (mxo/collect-macroexpand-edges file-ns ids) []))
     :collect-edn-fn   (fn [ids] (collect-edn edn-trees-data ids))
     :collect-schema-fn (fn [ids] (schema-edge/collect-schema-edges file-ns ids))
     :collect-render-fn (rcollect/build-render-collector file-ns)
     :cljel-call-graph (:call-graph cljel-edges)}))
