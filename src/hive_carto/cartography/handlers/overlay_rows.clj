;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.handlers.overlay-rows
  "Worktree overlay for edge rows. A worktree scope is indexed as a delta of
   its parent, so an edge query addressed to it also answers parent rows
   that name the main checkout's paths. A parent row whose file the worktree
   did NOT change is moved into the worktree directory; every other foreign
   row is left alone for `kg-queries/rows-in-scope` to drop."
  (:require [hive-carto.cartography.config :as config]
            [hive-carto.cartography.worktree :as wt]
            [hive-dsl.result :as r]
            [hive-system.fs.core :as hfs]))

(defn rebase-unchanged
  "Pure. `rows` with each `:file` under `main-dir` whose worktree-relative
   path is not in `changed` (a set of relative paths) moved under
   `worktree-dir`, when `exists?` says the moved file is there. Rows outside
   `main-dir`, rows in the delta and rows whose moved file is absent are
   returned unchanged. Metadata on `rows` is preserved."
  [rows {:keys [main-dir worktree-dir changed exists?]}]
  (let [prefix (if (.endsWith ^String main-dir "/") main-dir (str main-dir "/"))]
    (with-meta
      (mapv (fn [{:keys [file] :as row}]
              (let [f (some-> file str)]
                (if (and f (.startsWith ^String f prefix)
                         (not (contains? changed (subs f (count prefix)))))
                  (let [moved (wt/rebase-path main-dir worktree-dir f)]
                    (if (exists? moved) (assoc row :file moved) row))
                  row)))
            rows)
      (meta rows))))

(defn rebase-into-worktree
  "`rows` answered for `scope` with unchanged parent rows rebased into the
   worktree `scope` names. `rows` unchanged when the scope names no
   worktree, or when git cannot say what the worktree changed (an unknown
   delta never licenses a rebase)."
  [rows scope]
  (or (r/rescue nil
        (when-let [{:keys [main-dir worktree-dir]} (config/worktree-of-scope scope)]
          (when-let [{:keys [changed untracked]} (wt/git-delta main-dir worktree-dir)]
            (rebase-unchanged rows {:main-dir     main-dir
                                    :worktree-dir worktree-dir
                                    :changed      (into (set changed) untracked)
                                    :exists?      #(boolean (:ok (hfs/file? %)))}))))
      rows))
