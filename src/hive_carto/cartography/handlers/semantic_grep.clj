;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.semantic-grep
  "Boundary handler for the `semantic-grep` codebase-map command.

   Wraps `cartography.semantic-grep/semantic-grep` (Pipeline) and converts
   its hit-seq into an MCP text-result envelope."
  (:require [clojure.string :as str]
            [hive-dsl.result :as r]
            [hive-carto.cartography.config :as config]
            [hive-carto.cartography.handlers.common
             :refer [text-result error-result coerce-int]]
            [hive-carto.cartography.semantic-grep :as sg]
            [hive-carto.cartography.handlers.scope-hint :as scope-hint]))

;; =============================================================================
;; Param coercion
;; =============================================================================

(defn- coerce-pattern
  "Pass strings through; coerce nil → nil. Lane B uses substring match
   in semantic-grep/name-pattern->pred — no regex compilation."
  [v]
  (cond
    (nil? v)     nil
    (string? v)  (when-not (str/blank? v) v)
    :else        nil))

;; =============================================================================
;; Boundary
;; =============================================================================

(defn handle-semantic-grep
  "Semantic carto search — embedding-ranked structural-grep.

   Params:
     :query       (required) natural-language search string
     :scope       project-id (default: caller's resolved scope)
     :limit       max hits (default 25)
     :ns-pattern  substring filter on namespace (string)
     :form-type   :defn / :defmacro / etc.
     :visibility  \"public\" | \"private\"

   Response (text-result):
     {:command   \"semantic-grep\"
      :query     str
      :scope     str
      :scope-source kw
      :count     N
      :hint      str-or-nil
      :results   [{:qn :ns :name :form-type :visibility :score :preview}]}

   :scope-source is :explicit or :derived-from-cwd; a zero-hit result answered
   from a cwd-guessed scope carries a :hint saying so, so the 0 is never read
   as 'this code does not exist'."
  [{:keys [query scope scope-source limit ns-pattern form-type visibility]}]
  (if (or (nil? query) (and (string? query) (str/blank? query)))
    (error-result "Provide :query — natural-language search string")
    (let [lim  (or (coerce-int limit) 25)
          res  (sg/semantic-grep
                 {:query      query
                  :scope      scope
                  :limit      lim
                  :ns-pattern (coerce-pattern ns-pattern)
                  :form-type  form-type
                  :visibility visibility})]
      ;; A backend failure is NOT an empty result set. Reporting
      ;; {:count 0 :results []} for :qdrant/no-embedder or undecodable rows is
      ;; what let carto semantic search look merely unlucky for months.
      (if (r/err? res)
        (error-result (str "semantic-grep backend failure: " (pr-str res)))
        (let [scope* (config/resolve-scope-or-pwd scope)]
          (text-result (merge {:command "semantic-grep"
                               :query   query
                               :scope   scope*
                               :limit   lim
                               :count   (count res)
                               :results (vec res)}
                              ;; :ns-pattern is a SUBSTRING filter here, not a
                              ;; glob — it never earns the literal-metachar
                              ;; clause, so only the scope clause is offered.
                              (scope-hint/scope-report
                               {:hit-count    (count res)
                                :scope        scope*
                                :scope-source scope-source}))))))))
