;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.api
  "REPL-first, map-first carto query facade — the single ergonomic entry
   point for querying the codebase map from any nREPL, test, or tool.

   Every fn defaults its :scope from the JVM cwd (HCR walk-up) so a bare
   call just works; pass :scope to override. These are PLAIN fns returning
   DATA — no MCP envelope. The MCP carto verbs and these fns share the same
   underlying query logic (hive-carto.cartography.query +
   .query.datalog), so REPL and tool answers stay identical (single source
   of truth). Calls go through namespace aliases (var-indirected at the call
   site) so reloading the impl namespaces propagates live.

   Examples:
     (require '[hive-carto.cartography.api :as carto])
     (carto/ns-forms \"hive-carto.cartography.query\")
     (carto/fn-info \"hive-carto.cartography.api/datalog\")
     (carto/datalog \"[:find ?rel (count ?e) :where [?e :kg-edge/relation ?rel]]\")
     (carto/impact \"some.ns/target\" :depth 3)"
  (:require [hive-carto.cartography.query :as q]
            [hive-carto.cartography.query.datalog :as qd]
            [hive-carto.cartography.api.scope :as scope]
            [hive-carto.cartography.baseline.polyglot :as pg]
            [hive-carto.cartography.config :as cfg]
            [hive-dsl.result :as r]
            [hive-carto.cartography.scan.tags :as tags]))

(defn ns-forms
  "All forms in a namespace (protocols/records/defns/defs), map-first.
   Returns {:namespace :form-count :forms :markdown}."
  [ns-name & {:keys [scope]}]
  (q/query-namespace ns-name {:scope (scope/default-scope scope)}))

(defn fn-info
  "A function's source + callers + callees from the KG.
   Returns {:function :entry-id :callers :callees :markdown}."
  [qn & {:keys [scope]}]
  (q/query-function qn {:scope (scope/default-scope scope)}))

(defn impact
  "KG impact analysis: what depends on `target` (depth default 2).
   Returns {:dependents :depth :direct :hops :summary}, dependents grouped
   by hop distance and edge kind (see `query/query-impact`)."
  [target & {:keys [scope depth]}]
  (q/query-impact target {:scope (scope/default-scope scope) :depth depth}))

(defn polyglot-stale
  "The FOREIGN tier's staleness for `scope`, read from its own hash namespace,
   or a reason there is none.

   Returns `query-stale`'s shape plus the `:strategy` `auto` routes on
   (:cold | :warm-stale | :warm-fresh | :none). Two refusals, neither of which
   may be read as clean:
     :unresolvable  the scope names no directory on this host
     :unavailable   the read itself failed

   Never throws."
  [scope]
  (r/rescue {:strategy :unavailable}
    (let [{:keys [project-id project-dir]} (cfg/resolve-scan-scope scope)]
      (if-not (and (string? project-dir)
                   (.isDirectory (java.io.File. ^String project-dir)))
        {:strategy :unresolvable}
        (let [state (pg/collect-state {:scope project-id :scope-dir project-dir})]
          (-> state
              (dissoc :stored-hashes :probe)
              (assoc :strategy (:strategy (pg/classify state)))))))))

(defn stale
  "Files changed/added/deleted vs stored content hashes for the scope, PER TIER.

   The CLOJURE tier's answer is the top level, shape unchanged:
   {:stale-files :total-tracked :changed-count :added-detection ...}.
   `:polyglot` carries the FOREIGN tier's own answer plus its `:strategy` — see
   `polyglot-stale`. The two are reported side by side and never summed: a
   single count cannot say which tier is stale.

   `:polyglot-fn` (scope -> map) is an injectable seam, defaulting to the live
   read."
  [& {:keys [scope polyglot-fn]}]
  (let [scope (scope/default-scope scope)]
    (assoc (q/query-stale {:scope scope})
           :polyglot ((or polyglot-fn polyglot-stale) scope))))

(defn tracked-by-tier
  "[:clojure N :polyglot N]: how many files each tier has a content hash for,
   read from that tier's OWN hash namespace.

   A store read only: no filesystem walk, so this is cheap enough to answer on
   a status poll, unlike `stale`.

   `:polyglot 0` means the foreign tier has no baseline for this scope. That is
   NOT the same claim as the scope having no foreign source: only a walk can
   say that, and this does not walk.

   A read with no ANSWER answers nil for that tier, never 0: \"could not read\"
   is not \"zero tracked\". Both shapes of no answer are nil — a throw, and the
   nil the entry-query layer already returns for an unreachable store, which
   is the shape that actually arrives and which `count` would silently turn
   into 0. An empty map is a real answer and stays 0.
   OPTS `:hashes-fn` is the stored-hash read port (default
   `query/get-stored-hashes`), injectable so the per-tier tag can be observed."
  ([scope] (tracked-by-tier scope {}))
  ([scope {:keys [hashes-fn] :or {hashes-fn q/get-stored-hashes}}]
   (let [scope (scope/default-scope scope)
         read  (fn [opts]
                 (let [h (try (hashes-fn (assoc opts :scope scope))
                              (catch Exception _ nil))]
                   (if (nil? h) nil (count h))))]
     {:clojure  (read {})
      :polyglot (read {:hash-tag tags/polyglot-hash-tag})})))

(defn datalog
  "Read-only Datalog over the :carto code-graph slot (730k+ edges). `dl` is
   an EDN string / vector / map. Returns the plain result map
   {:success :slot :result-count :truncated :results}. Mutating syntax and
   as-of are rejected (carto is non-temporal). Scope-independent — the
   :carto slot is a single cross-project code-graph."
  [dl & {:keys [inputs limit]}]
  (qd/query-carto-datalog {:datalog dl :inputs inputs :limit limit}))

(defn q
  "Short alias for `datalog`."
  [dl & opts]
  (apply datalog dl opts))
