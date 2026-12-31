;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.apply.propagation.row-scope
  "Which project-id a foreign re-index's rows were WRITTEN under. Pure.

   A git worktree has its own scope id, `<parent>@<branch>`, and the polyglot
   leg writes the worktree's rows under it. The caller addressed the worktree
   by its absolute path, and the store matches project-id exactly, so counting
   the file's rows under the path found none: every Zig or Go edit in a
   worktree landed, indexed, and was reported `immediate reindex failed`
   (frictions 20261007220612-02758033, 20261007223209-0d5e7813). The leg names the scope it wrote; the count asks
   that one."
  (:require [malli.core :as m]))

(def RowScopeInput
  "The leg's answer and the project-id the caller resolved from its scope."
  [:map
   [:leg [:maybe :map]]
   [:project-id [:maybe :string]]])

(defn written-scope
  "The project-id to count a re-indexed file's rows under: the scope the leg
   says it wrote, else the caller's own."
  [{:keys [leg project-id]}]
  (let [s (:scope leg)]
    (if (and (string? s) (seq s)) s project-id)))

(m/=> written-scope [:=> [:cat RowScopeInput] [:maybe :string]])
