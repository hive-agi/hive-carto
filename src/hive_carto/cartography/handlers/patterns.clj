;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.patterns
  "Handlers for the `patterns-list` / `patterns-run` commands — the MCP
   projection of the named-pattern library.

   Thin by construction: both handlers are one call into
   `patterns.core`, which is the same call `q/patterns` and `q/pattern` make
   from the REPL. The acceptance condition of the [CARTO-QUERY] epic is that
   the two surfaces cannot answer differently, and the only way to guarantee
   that is for neither to hold logic of its own.

   Requiring `patterns.builtin` registers the shipped library at load."
  (:require [hive-carto.cartography.handlers.common
             :refer [text-result error-result coerce-int]]
            [hive-carto.cartography.patterns.builtin]
            [hive-carto.cartography.patterns.core :as registry]
            [hive-carto.cartography.patterns.system]))

(defn handle-patterns-list
  "List the saved patterns: key, name, description, kind, tags."
  [_params]
  (text-result
   {:command  "patterns-list"
    :count    (count (registry/list-patterns))
    :patterns (registry/list-patterns)}))

(defn handle-patterns-run
  "Run one saved pattern against a scope.

   `:pattern-key` names the rule (`patterns-list` enumerates them). `:limit`
   truncates the hit list; the reported `:count` stays the FULL count and a
   truncated response says so, so a cap can never read as a clean scope."
  [{:keys [pattern-key scope limit] :as params}]
  (if-not pattern-key
    (error-result (str "patterns-run needs :pattern-key — one of "
                       (pr-str (vec (sort (registry/known-keys))))))
    (try
      (let [n   (coerce-int limit)
            run (registry/run-pattern pattern-key (assoc params :scope scope))
            hits (:hits run)
            shown (if (and n (pos? n)) (vec (take n hits)) hits)]
        (text-result
         (cond-> (assoc run :hits shown)
           (not= (count shown) (count hits))
           (assoc :truncated true :shown (count shown)))))
      (catch clojure.lang.ExceptionInfo e
        (error-result (str (ex-message e) " " (pr-str (ex-data e)))))
      (catch Exception e
        (error-result (str "patterns-run failed: " (ex-message e)))))))
