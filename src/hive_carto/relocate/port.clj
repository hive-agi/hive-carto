;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.relocate.port
  "Ports (DIP seams) the relocation boundary depends on — pure protocols, no
   impls. The boundary is written against these; plugins provide the effectful
   realizations, tests provide fakes. Swapping a provider changes nothing above
   the port (LSP/OCP). IRefScan and IDepManifest are declared here so the
   boundary's shape is stable ahead of their impls.")

(defprotocol IRepoFs
  "Read-only view of a repository's source tree."
  (-source-files [this repo]
    "All source files under `repo`'s index-roots as absolute paths, including
     files under roots an ignore config would drop — so ignored-but-referenced
     files stay visible to the closure check.")
  (-source-roots [this repo]
    "The repo's resolved index-roots (relative dirs), or nil for a fresh repo
     with no project manifest.")
  (-read-file [this path] "File text as a string.")
  (-git-clean? [this repo] "True when `repo`'s worktree has no uncommitted changes."))

(defprotocol INsLayering
  "Namespace-level dependency layering over a repo's source."
  (-ns-deps [this repo ns-files]
    "Dependency adjacency {from-ns [to-ns ..]} over the `ns-files` ([ns file]
     pairs), restricted so both endpoints are members of the ns-file set. An
     edge from -> to means `from` requires `to`."))

;; --- declared here; impls provided by a plugin ---------------------------

(defprotocol IRefScan
  "Cross-repo dangling-reference scan."
  (-dangling-refs [this repo sigma] "References that would dangle after a relocation."))

(defprotocol IDepManifest
  "deps.edn / project-manifest reader."
  (-declared-deps [this repo] "The repo's declared dependency coordinates."))
