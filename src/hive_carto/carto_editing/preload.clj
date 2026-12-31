;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.preload
  "Eager-load carto-editing namespaces whose first-call class-load was
   the source of REPL hangs on greenfield carto operations
.

   `apply-patch!` calls `verify-isomorphism` via `requiring-resolve` to
   avoid compile-time coupling. The lazy resolve is cheap once loaded —
   but the first hit cold-loads `queries.clj` plus its transitive deps
   (rewrite-clj.zip, carto config, knowledge-graph edge bridges, …),
   which is reported to block the calling REPL for 60+ seconds on
   under-warmed processes.

   Calling `(preload!)` from `hive-knowledge.init/init!` pays that cost
   once at addon startup so the first user-facing carto edit returns
   in milliseconds. The namespace is intentionally dependency-light: a
   single `require` block, no protocol bodies, no top-level state.

   Idempotent — Clojure's namespace loader is the cache."
  (:require [hive-spi.log.ports :as log]
            [hive-dsl.result :as r]))

(defn preload!
  "Eagerly load carto-editing namespaces used through requiring-resolve
   in the apply-patch! verify path. Returns {:loaded [...] :failed [...]}.

   Failures are logged but never thrown — preload is best-effort; if a
   namespace can't load (FOSS-only deployment, missing optional dep) the
   lazy requiring-resolve at call time will surface the error then."
  []
  (let [targets ['hive-carto.carto-editing.queries
                 'hive-carto.carto-editing.errors
                 'hive-carto.carto-editing.protocols]
        results (mapv (fn [sym]
                        (let [r (r/rescue ::failed (require sym))]
                          [sym (if (= ::failed r) :failed :loaded)]))
                      targets)
        loaded  (mapv first (filter #(= :loaded (second %)) results))
        failed  (mapv first (filter #(= :failed (second %)) results))]
    (when (seq failed)
      (log/warn "carto-editing preload: failed to load" failed))
    (log/debug "carto-editing preload:" (count loaded) "of" (count targets) "loaded")
    {:loaded loaded :failed failed}))
