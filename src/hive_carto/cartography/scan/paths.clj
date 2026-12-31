;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.paths
  "Pure LSP file-URI / workspace-root path helpers for the scan pipeline.
   No IO, no state. Public: used by scan (make-path-remapper)."
  (:require [clojure.string :as str]))

(defn file-uri->path
  "Strip a file:// prefix from a URI, returning a plain path string."
  [uri]
  (if (and (string? uri) (str/starts-with? uri "file://"))
    (subs uri 7)
    (str uri)))

(defn derive-lsp-file-root
  "Derive the common source root from LSP var-defs by stripping the first
   file URI at a known source segment (/src/ /test/ /resources/ /dev/).
   Returns the root path or nil."
  [var-defs]
  (when-let [first-file (some-> var-defs first :file str)]
    (let [path (file-uri->path first-file)
          idx  (or (str/index-of path "/src/")
                   (str/index-of path "/test/")
                   (str/index-of path "/resources/")
                   (str/index-of path "/dev/"))]
      (when idx (subs path 0 idx)))))

(defn first-file-path
  "Strip file:// from the first var-def's :file, or nil when var-defs is empty."
  [var-defs]
  (some-> var-defs first :file str file-uri->path))

(defn workspace-mount-remapper
  "Build a /workspace-prefix -> ws-root path-rewrite fn, or nil when ws-root
   is nil."
  [ws-root]
  (when ws-root
    (fn [path] (str/replace path #"^/workspace" ws-root))))
