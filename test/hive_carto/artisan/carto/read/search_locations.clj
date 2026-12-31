;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.read.search-locations
  "The location ports a store-stubbed `carto-search` test must also stub.

   Stubbing the store (`resolve/query-memory`) is not enough to make a search
   test hermetic. A single-scope search confines its rows to the scope's root
   (`search/scope-bounds`), and that root comes from `path-anchor/*anchor*`,
   whose host implementation asks `config/scope->project-dir`. For a fixture
   pid such as \"acme-go\" or \"hive-mcp\" that answer depends on WHERE the
   checkout sits: under the hive workspace the project tree knows a real
   directory of that name, the fixture rows (\"/r/...\", \"/tmp/...\") lie
   outside it, and every row is dropped as out-of-scope. From a tmp checkout
   no root resolves and every row survives. Same code, different answer.

   `hermetic-locations` binds both ports to data: no root for any scope (so
   no confinement), every path present, no linked worktrees. Use it as an
   :each fixture."
  (:require [hive-carto.artisan.carto.read.search :as search]
            [hive-carto.cartography.path-anchor :as anchor]))

(def rootless-anchor
  "An anchor that resolves no project root and treats every path as present."
  (reify anchor/IPathAnchor
    (-root [_ _] nil)
    (-exists? [_ _] true)))

(defn hermetic-locations
  "clojure.test fixture: run `t` with the search location ports bound to
   data (`rootless-anchor`, no worktrees)."
  [t]
  (binding [anchor/*anchor*        rootless-anchor
            search/*worktree-dirs* (constantly [])]
    (t)))
