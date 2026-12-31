;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.query.datalog
  "Map-first, read-only Datalog over the :carto codebase-graph slot.

   The carto code-graph (Datalevin :carto slot) is queryable as DATA from
   any REPL, test, or MCP verb — no envelope, zero disk IO. Parse, the
   read-only mutating-form? gate, and the result cap are NOT re-implemented
   here: this ns delegates to the one shared engine
   `hive-carto.cartography.handlers.datalog/run`, so there is exactly
   one safety gate for both kg/datalog (:default) and carto/datalog (:carto).

   `query-carto-datalog` is the plain-fn entrypoint REPL/MCP callers use
   directly (returns the runner's plain result map verbatim). The DIP seam
   for a test double or an alternate code-graph backend is
   `hive-carto.cartography.repository/ICartoRawDatalog` (a Result-
   returning `-query`), which supersedes the former local `ICartoDatalogQuery`."
  (:require [clojure.walk :as walk]
            [hive-dsl.result :refer [rescue]]
            [clojure.edn :as edn]
            [clojure.string :as str]))

(defn json-faithful-results
  "Project a Datalog result structure so its keyword/symbol leaves survive
   JSON serialization WITHOUT losing their namespace.

   `clojure.data.json/write-str` renders keyword *values* via `name`, so
   :kg-edge/relation serializes to \"relation\" and two distinct attributes
   that share a name (:kg-edge/project-id vs :carto-snippet/project-id)
   collapse to one indistinguishable \"project-id\". That makes the JSON
   result set lossy and ambiguous — fatal for schema discovery and for any
   query whose `:find` binds attributes or relation keywords. This projection
   stringifies every keyword/symbol leaf to its FULL printed form
   (colon-prefixed for keywords, EDN-readable back to the original) so the
   namespace is preserved verbatim; strings, numbers, booleans and nil pass
   through untouched.

   Pure. Applied ONLY at the MCP/JSON emit boundary — the in-process
   `query-carto-datalog` result keeps real keywords for REPL/EDN callers."
  [results]
  (walk/postwalk
   (fn [x] (if (or (keyword? x) (symbol? x)) (str x) x))
   results))

(defn- engine
  "Var-indirected handle to the shared read-only runner (live-reload safe —
   resolves the var on every call rather than capturing a stale fn value,
   per an earlier design decision)."
  []
  (rescue nil
    (requiring-resolve 'hive-carto.cartography.handlers.datalog/run)))

(defn scopeable-entity-vars
  "Map {scope-attr #{entity-var ...}} for each logic var in ENTITY position of
   a datom clause whose attribute belongs to a scope-bearing :carto family.
   Families -> the attribute that constrains an in-scope entity:
   :kg-edge/* -> :kg-edge/scope, :disc/* -> :disc/project-id,
   :carto.scan-state/* -> :carto.scan-state/project-id. A var is a symbol whose
   name starts with '?'; wildcards and literal eids are ignored. Pure; walks
   raw EDN."
  [q]
  (let [attr-of {"kg-edge"          :kg-edge/scope
                 "disc"             :disc/project-id
                 "carto.scan-state" :carto.scan-state/project-id}
        acc     (volatile! {})]
    (walk/postwalk
     (fn [x]
       (when (and (vector? x) (>= (count x) 2)
                  (symbol? (first x))
                  (str/starts-with? (name (first x)) "?")
                  (keyword? (second x)))
         (when-let [attr (attr-of (namespace (second x)))]
           (vswap! acc update attr (fnil conj #{}) (first x))))
       x)
     q)
    @acc))

(defn inject-scope
  "Append in-scope constraints to `q`'s :where for every scopeable entity var
   (see scopeable-entity-vars), narrowing results to `scope`. Returns
   {:query q' :applied? bool :on [scope-attr ...]}; when q binds no scope-bearing
   entity var it is returned unchanged with :applied? false. Handles the vector
   [:find ... :where c...] and map {:find ... :where [...]} query forms; any
   other shape is returned unchanged. Pure."
  [q scope]
  (let [svars   (scopeable-entity-vars q)
        clauses (vec (for [[attr vars] svars, v vars] [v attr scope]))]
    (if (empty? clauses)
      {:query q :applied? false :on []}
      (let [q' (cond
                 (map? q)    (update q :where (fnil into []) clauses)
                 (vector? q) (into q clauses)
                 :else       q)]
        {:query q' :applied? (not= q' q) :on (vec (keys svars))}))))

(defn query-carto-datalog
  "Run a read-only Datalog query over the :carto codebase-graph slot.

   `spec` keys: :datalog (EDN string | vector | map, required), :inputs
   (optional extra Datalog inputs), :limit (optional cap, default 1000),
   :scope (optional project-id/scope string). `:as-of` is intentionally
   dropped — the :carto slot (Datalevin) is non-temporal; bitemporal queries
   belong on kg/datalog (:default).

   With :scope, in-scope constraints are appended to the query's :where for
   every entity var bound in a :kg-edge/*, :disc/*, or :carto.scan-state/*
   datom, filtering results to that scope (echoed back as :scope). A query that
   binds no such var runs UNSCOPED and carries a loud :warnings note.

   Returns the shared runner's plain result map (see handlers.datalog/run-one),
   augmented with :scope when supplied; or {:success false :error <msg>}."
  [{:keys [datalog inputs limit scope]}]
  (if-let [run (engine)]
    (let [scope* (when (and (string? scope) (not (str/blank? scope))) (str/trim scope))
          q-edn  (cond (vector? datalog) datalog
                       (map? datalog)    datalog
                       (string? datalog) (rescue nil (edn/read-string datalog))
                       :else             nil)
          scoped (when (and scope* q-edn) (inject-scope q-edn scope*))
          run-q  (if (:applied? scoped) (:query scoped) datalog)
          r      (run {:datalog run-q :inputs inputs :limit limit :slot :carto})]
      (cond-> r
        scope* (assoc :scope scope*)
        (and scope* (not (:applied? scoped)))
        (update :warnings (fnil conj [])
                (str "scope \"" scope* "\" not applied: query binds no "
                     ":kg-edge/:disc/:carto.scan-state entity var to constrain; "
                     "it ran against the whole shared :carto graph. Add e.g. "
                     "[?e :kg-edge/scope \"" scope* "\"] to filter."))))
    {:success false
     :error "carto datalog engine unavailable (handlers.datalog/run unresolved)"}))