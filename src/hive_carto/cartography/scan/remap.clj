;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.remap
  "L5 LSP-workspace -> disk path remapping for the scan pipeline. Pure
   orchestration over scan.paths helpers and an injected ILocationResolver
   (scan.ports); the only residual effect is java.io.File existence probing
   (an IFileProbe seam lands at step 21)."
  (:require [clojure.string :as str]
            [hive-spi.log.ports :as log]
            [hive-carto.cartography.scan.paths :as paths]
            [hive-carto.cartography.scan.ports :as ports]))

(defn make-path-remapper
  "Return a fn remapping LSP workspace paths to disk paths, or identity when no
   remap applies. Effects are injected: `resolver` (ILocationResolver) supplies
   project-dir / workspace-root, `probe` (IFileProbe) answers on-disk existence.
   Resolution order (lsp-root derivable):
   1. lsp-root exists on disk -> identity.
   2. /workspace-mount rewrite when it resolves the first file on disk
      (whole-tree translation; correct for multi-module monorepo layouts).
   3. resolver -project-dir (HCR/HIVE_ROOT) single-root prefix replace when it
      resolves the first file (covers projects mounted outside workspace-root).
   4. fall back to whichever of (2)/(3) is available when the probe resolves
      neither; a caller-supplied `project-dir` that exists on disk outranks the
      ambient workspace mount there, so a nested absolute scope maps to itself
      instead of to whatever /workspace happens to be mounted at.
   No-derive branch: /workspace-prefixed first file -> blanket rewrite.
   Warns when all strategies fail (scan would otherwise silently index 0 forms)."
  [resolver probe project-id project-dir var-defs]
  (let [ws-root    (ports/-workspace-root resolver)
        ws-rewrite (paths/workspace-mount-remapper ws-root)]
    (if-let [lsp-root (paths/derive-lsp-file-root var-defs)]
      (if (ports/-exists? probe lsp-root)
        identity
        (let [scoped-dir (when (and project-dir (ports/-exists? probe project-dir))
                           project-dir)
              actual     (or scoped-dir
                             (ports/-project-dir resolver project-id))
              ws-remap   (when (and ws-rewrite (str/starts-with? lsp-root "/workspace"))
                           ws-rewrite)
              dir-remap  (when actual
                           (fn [path] (str/replace path lsp-root actual)))
              fallback   (if scoped-dir
                           (or dir-remap ws-remap)
                           (or ws-remap dir-remap))
              first-path (paths/first-file-path var-defs)
              resolves?  (fn [rf] (boolean (and rf first-path
                                                (ports/-exists? probe (rf first-path)))))]
          (cond
            (resolves? ws-remap)
            (do (log/info "Cartography path remap (workspace-mount):"
                          "/workspace ->" ws-root "for lsp-root" lsp-root)
                ws-remap)

            (resolves? dir-remap)
            (do (log/info "Cartography path remap:" lsp-root "->" actual)
                dir-remap)

            fallback
            (do (log/info "Cartography path remap (probe inconclusive):"
                          "ws-mount?" (some? ws-remap) "dir-replace?" (some? dir-remap)
                          "scoped-dir?" (some? scoped-dir)
                          "project-id" (pr-str project-id))
                fallback)

            :else
            (do (log/warn "Cartography path remap unresolved:"
                          "lsp-root" lsp-root "missing on disk and no"
                          "project-dir for project-id" (pr-str project-id)
                          "- scan will index 0 forms. Pass scope as an"
                          "absolute path to an existing directory, or"
                          "register the project in hive-mcp.project.tree.")
                identity))))
      (let [first-path (paths/first-file-path var-defs)]
        (if (and ws-rewrite first-path (str/starts-with? first-path "/workspace"))
          (do (log/info "Cartography path remap (workspace-mount, no-derive):"
                        "/workspace ->" ws-root
                        "(first file" (pr-str first-path)
                        "lacks a recognised source segment;"
                        "project-id" (pr-str project-id) ")")
              ws-rewrite)
          identity)))))
