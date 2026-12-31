;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.reconcile.edges
  "Mark-and-sweep retraction of stale cartography KG edges.

   Leaf of the reconcile root (hive-carto.cartography.reconcile), which
   re-exports the two public sweeps. Sibling: reconcile.entries (retracts
   stale form-index SNIPPET rows). This leaf owns the KG-edge slot; edges
   and snippets are distinct backends, hence distinct leaves.

   THE PROBLEM
   -----------
   Scan writes carto edges with a deterministic `:kg-edge/id`
   (`identity/canonical-edge-id` on (from, to, relation, scope,
   source-type)). `:kg-edge/id` is `:db.unique/identity`, so a re-scan
   UPSERTS each re-found edge in place rather than appending a duplicate.
   That kills DUPLICATE rows — but it is monotonic: an edge whose source
   form was deleted, renamed, or whose call was removed is simply *not
   re-found*, so it is never upserted and never retracted. Orphan edges
   accumulate forever. (Live proof 2026-05-22: hive-mcp carried 649,689
   carto edges, 50% frozen at a `:kg-edge/last-verified` of 2026-05-13 —
   never re-verified across 9 days of scans.)

   THE SWEEP
   ---------
   Every edge upsert stamps `:kg-edge/last-verified now`. So after a scan
   that re-found an edge, its `last-verified` is >= the scan's start time.
   An edge NOT re-found keeps its older `last-verified`. Mark-and-sweep:

     retract every cartography edge in `scope` OF THE SWEEPING ENGINE'S
     OWN TIER whose `:kg-edge/last-verified` predates `scan-start`.

   - `sweep-full-scope!` — a complete `scan-project!` visits every file in
     the scope, so every live edge is re-stamped. Safe to sweep the whole
     scope by timestamp.
   - `sweep-files!` — an incremental `scan-files!` visits only a subset, so
     we restrict the sweep to edges whose `:kg-edge/from` is one of the
     freshly-rescanned form ids. Edges originating elsewhere are untouched.

   THE TIER GUARD
   --------------
   Mark-and-sweep is sound only over edges the completing pass re-stamps.
   `:kg-edge/created-by <cartography>` names the STORE SLOT, not the
   producer: polyglot scans (`:cbm-static`) and runtime-trace projections
   (`:runtime`) write through the same `scan.edge/->kg-edge-tx` and carry
   the same marker. A tier-blind timestamp sweep therefore retracted every
   one of them on the next Clojure scan — they were never candidates for
   re-stamping, so they always looked stale. Both timestamp sweeps now take
   a `tier-set` (default `tier/clojure-tier`) and constrain the query to
   it. The node-id sweeps below stay tier-blind on purpose: an edge whose
   endpoint snippet is gone is dangling regardless of who produced it.

   SAFETY
   ------
   Edge ids are DETERMINISTIC, so retraction is non-destructive: if a
   still-live edge is ever swept (e.g. a transient write failure left it
   un-restamped), the very next scan recreates it byte-identically. The
   sweep is therefore self-healing and idempotent. Callers gate it on a
   COMPLETE (non-aborted) scan so a heap-abort never sweeps files it never
   reached.

   Symmetric with `cartography.purge` (the wipe-everything recovery): both
   target the `:carto` slot via `hive-mcp.knowledge-graph.slots`, lazily
   resolved so hive-knowledge keeps zero compile-time coupling to hive-mcp."
  (:require [hive-dsl.result :as r]
            [hive-spi.log.ports :as log]
            [hive-carto.cartography.scan.tier :as tier]
            [hive-carto.cartography.slots :as slots]))

(defn- resolve-fn [sym]
  (r/rescue nil (requiring-resolve sym)))

(def ^:private retract-chunk-size
  "Entities per `:db/retractEntity` transact. Mirrors purge.clj — bounds
   per-tx heap on the one-time backlog sweep (can be 100K+ on first run)."
  1000)

(defn- carto-bridges
  "Resolve the :carto-slot query + transact bridges, or nil when no store
   provides them (FOSS-only / test stubs)."
  []
  (let [slots-query    (slots/slot-fn :query)
        slots-transact (slots/slot-fn :transact!)]
    (when (and slots-query slots-transact)
      {:query    (fn [q inputs] (slots-query :carto q (vec inputs)))
       :transact (fn [tx-data] (slots-transact :carto tx-data))})))

(defn- retract-eids!
  "Chunk-retract `eids` via `:db/retractEntity`. Per-chunk errors are
   isolated + logged. Returns the count actually submitted for retraction."
  [transact eids scope]
  (let [chunks   (partition-all retract-chunk-size eids)
        n-chunks (count chunks)]
    (reduce
     (fn [acc [i chunk]]
       (let [r (r/rescue {:err true}
                 (transact (mapv #(vector :db/retractEntity %) chunk)))]
         (if (:err r)
           (do (log/warn "carto/reconcile: retract chunk" (inc i) "of" n-chunks
                         "for scope" scope "failed — left in place")
               acc)
           (+ acc (count chunk)))))
     0
     (map-indexed vector chunks))))

(def ^:private full-scope-q
  "Stale-edge query: edges in `?scope` OF THE SWEEPING ENGINE'S OWN TIER,
   last-verified before `?cutoff`. `.before` on the inst is dialect-portable
   (validated on the live datalevin :carto slot).

   The `?source-type` collection binding is the tier guard, and it is what
   keeps the sweep sound: `:kg-edge/created-by \"cartography\"` marks the
   store slot, not the producer, so without it a Clojure scan retracts every
   polyglot and runtime-trace edge in the scope — neither of which it
   re-stamps. Passed as an `:in` binding rather than a predicate so the
   clause stays plain datalog across dialects.

   CLAUSE ORDER IS THE PLAN. The scope clause leads (an :avet range over one
   scope), then the date filter, then tier; the provenance marker is checked
   LAST. That marker is on every carto edge (~650k on hive-mcp), so leading
   with it materialised the whole slot before any filter ran. The clause
   SET is unchanged, so the answer is identical — proven against the old
   order by reconcile.query-order-test. The same rule orders every query in
   this namespace: most selective bound attribute first, marker last."
  '[:find ?e
    :in $ ?scope ?cutoff [?source-type ...]
    :where
    [?e :kg-edge/scope ?scope]
    [?e :kg-edge/last-verified ?lv]
    [(.before ^java.util.Date ?lv ?cutoff)]
    [?e :kg-edge/source-type ?source-type]
    [?e :kg-edge/created-by "cartography"]])

(def ^:private files-q
  "Stale-edge query restricted to edges originating from `?from` ids AND
   belonging to the sweeping engine's own tier. Same tier guard as
   `full-scope-q`: an incremental Clojure rescan of a file re-stamps only
   its Clojure-tier edges, so only those are candidates. Leads with the
   bound `?from` collection (a handful of forms), marker last."
  '[:find ?e
    :in $ ?scope ?cutoff [?from ...] [?source-type ...]
    :where
    [?e :kg-edge/from ?from]
    [?e :kg-edge/scope ?scope]
    [?e :kg-edge/last-verified ?lv]
    [(.before ^java.util.Date ?lv ?cutoff)]
    [?e :kg-edge/source-type ?source-type]
    [?e :kg-edge/created-by "cartography"]])

(def ^:private from-nodes-q
  "Cartography edges in `?scope` whose source is a removed snippet id."
  '[:find ?e
    :in $ ?scope [?node ...]
    :where
    [?e :kg-edge/from ?node]
    [?e :kg-edge/scope ?scope]
    [?e :kg-edge/created-by "cartography"]])

(def ^:private to-nodes-q
  "Cartography edges in `?scope` whose target is a removed snippet id."
  '[:find ?e
    :in $ ?scope [?node ...]
    :where
    [?e :kg-edge/to ?node]
    [?e :kg-edge/scope ?scope]
    [?e :kg-edge/created-by "cartography"]])

(def ^:private legacy-aggregate-ids-q
  "Legacy coordinate-less aggregates selected by their deterministic id.
   Scope + Carto provenance remain mandatory guards: even a malformed caller
   cannot retract a foreign edge merely by supplying an id-shaped string."
  '[:find ?e
    :in $ ?scope [?edge-id ...]
    :where
    [?e :kg-edge/id ?edge-id]
    [?e :kg-edge/scope ?scope]
    [?e :kg-edge/created-by "cartography"]])

(def ^:private legacy-located-aggregate-q
  "Source-located legacy aggregate selector. The no-`:col` clause is the
   critical guard: an exact occurrence at the same source line is never a
   retraction candidate. `:from` is intentionally not constrained because a
   scan may replace a duplicate snippet id for the same source definition."
  '[:find ?e
    :in $ ?scope [[?to ?relation ?source-type ?file ?line] ...]
    :where
    [?e :kg-edge/to ?to]
    [?e :kg-edge/scope ?scope]
    [?e :kg-edge/relation ?relation]
    [?e :kg-edge/source-type ?source-type]
    [?e :kg-edge/file ?file]
    [?e :kg-edge/line ?line]
    [?e :kg-edge/created-by "cartography"]
    (not [?e :kg-edge/col _])])

(def ^:private selector-query-chunk-size
  "Bound location-selector query input so a full scan never forms one giant
   Datalog collection binding."
  500)

(defn- valid-located-selector?
  [{:keys [to relation source-type file line]}]
  (and (some? to) (some? relation) (some? source-type)
       (string? file) (integer? line)))

(defn- selector->tuple
  [{:keys [to relation source-type file line]}]
  [to relation source-type file line])

(defn- sweep!
  "Run `query` → collect stale eids → chunk-retract via `transact`. Pure
   plumbing; the two public sweeps differ only in their query + inputs."
  [{:keys [query transact]} q inputs scope log-msg]
  (let [stale (mapv first (query q inputs))]
    (if (empty? stale)
      {:retracted 0 :scope scope}
      (do (log/info "carto/reconcile:" log-msg "— sweeping" (count stale)
                    "stale edges in scope" scope)
          {:retracted (retract-eids! transact stale scope) :scope scope}))))

(defn sweep-full-scope!
  "Retract every cartography edge in `scope` OF TIER `tier-set` whose
   `:kg-edge/last-verified` predates `scan-start`. Call ONLY after a
   COMPLETE (non-aborted) full pass of the engine that owns `tier-set` —
   every live edge of that tier has been re-stamped by then, so the
   survivors are genuine orphans (deleted/renamed forms, removed calls).

   `tier-set` defaults to `tier/clojure-tier`, the pipeline behind
   `scan-project!`. Edges of any other tier — polyglot providers,
   runtime-trace observations — are invisible to this query no matter how
   old they are, because this scan never had the chance to re-stamp them.

   `scan-start` is a `java.util.Date` captured before the scan's edge
   phase. `bridges` is injectable for tests (default: the live :carto
   slot). Returns {:retracted N :scope scope} (or {:retracted 0 :reason ..}
   when the KG bridge is unavailable). Best-effort + non-throwing."
  ([scope scan-start] (sweep-full-scope! scope scan-start (carto-bridges)))
  ([scope scan-start bridges] (sweep-full-scope! scope scan-start bridges tier/clojure-tier))
  ([scope ^java.util.Date scan-start bridges tier-set]
   (let [tiers (vec tier-set)]
     (cond
       (empty? tiers) {:retracted 0 :reason :empty-tier-set :scope scope}
       (nil? bridges) {:retracted 0 :reason :kg-bridge-unavailable :scope scope}
       :else (sweep! bridges full-scope-q [scope scan-start tiers] scope
                     (str "full-scope (" (count tiers) " tiers)"))))))

(defn sweep-files!
  "Retract cartography edges in `scope` whose `:kg-edge/from` is one of
   `from-ids` AND whose `:kg-edge/last-verified` predates `scan-start`.
   Call after a COMPLETE incremental `scan-files!` — restricting to the
   freshly-rescanned form ids means edges from un-rescanned files are
   never touched.

   `from-ids` is the set of entry-ids of the forms scanned this pass
   (i.e. `(vals (:all-ids core-r))`). `tier-set` defaults to
   `tier/clojure-tier`; foreign-tier edges out of the same forms survive,
   since this pass never re-stamped them. `bridges` is injectable for
   tests. No-op when `from-ids` is empty. Best-effort + non-throwing."
  ([scope from-ids scan-start] (sweep-files! scope from-ids scan-start (carto-bridges)))
  ([scope from-ids scan-start bridges]
   (sweep-files! scope from-ids scan-start bridges tier/clojure-tier))
  ([scope from-ids ^java.util.Date scan-start bridges tier-set]
   (let [from-ids (vec (distinct from-ids))
         tiers    (vec tier-set)]
     (cond
       (empty? from-ids)        {:retracted 0 :scope scope}
       (empty? tiers)           {:retracted 0 :reason :empty-tier-set :scope scope}
       (nil? bridges)           {:retracted 0 :reason :kg-bridge-unavailable :scope scope}
       :else (sweep! bridges files-q [scope scan-start from-ids tiers] scope
                     (str "files (" (count from-ids) " forms, "
                          (count tiers) " tiers)"))))))

(defn retract-superseded-aggregate-edges!
  "Retract legacy aggregate rows made redundant by a complete occurrence write.

   `legacy-edge-ids` must contain only coordinate-less canonical edge ids from
   `scan.edge/superseded-aggregate-edge-ids`. That pure classifier emits an id
   only when every current sibling of its structural tuple has an exact
   file/line/column; a current unlocated sibling keeps its aggregate row. This
   leaf verifies Carto provenance + scope again, then retracts matching entity
   ids in bounded chunks. It never guesses a source coordinate.

   Call only after a COMPLETE edge phase. A partial write keeps legacy rows as
   the rollback-safe representation until a later clean scan can prove
   supersession."
  ([scope legacy-edge-ids]
   (retract-superseded-aggregate-edges! scope legacy-edge-ids (carto-bridges)))
  ([scope legacy-edge-ids bridges]
   (let [legacy-edge-ids (vec (distinct (remove nil? legacy-edge-ids)))]
     (cond
       (empty? legacy-edge-ids)
       {:retracted 0 :requested 0 :scope scope}

       (nil? bridges)
       {:retracted 0 :requested (count legacy-edge-ids)
        :reason :kg-bridge-unavailable :scope scope}

       :else
       (let [{:keys [query transact]} bridges
             eids (->> (r/rescue []
                          (query legacy-aggregate-ids-q [scope legacy-edge-ids]))
                       (keep first)
                       distinct
                       vec)]
         {:retracted (retract-eids! transact eids scope)
          :requested (count legacy-edge-ids)
          :matched   (count eids)
         :scope     scope})))))

(defn retract-superseded-located-aggregate-edges!
  "Retract partial legacy aggregates that a fresh exact occurrence supersedes.

   Each selector is `{:to :relation :source-type :file :line}` from
   `scan.edge/superseded-located-aggregate-selectors`. The selector says every
   CURRENT fact at that physical source line is exact; this leaf additionally
   requires Carto provenance, scope, matching relation/provenance/location, and
   absence of `:kg-edge/col` before retracting. Thus an old duplicate caller-id
   can be cleaned up, while a genuinely coordinate-less or current-unlocated
   edge remains intact.

   Call only after a COMPLETE edge phase. Query selectors in bounded batches;
   bridge and transaction behavior matches the identity-based migration."
  ([scope selectors]
   (retract-superseded-located-aggregate-edges! scope selectors (carto-bridges)))
  ([scope selectors bridges]
   (let [selectors (->> selectors
                        (filter valid-located-selector?)
                        distinct
                        (sort-by (juxt :to :relation :source-type :file :line))
                        vec)]
     (cond
       (empty? selectors)
       {:retracted 0 :requested 0 :scope scope}

       (nil? bridges)
       {:retracted 0 :requested (count selectors)
        :reason :kg-bridge-unavailable :scope scope}

       :else
       (let [{:keys [query transact]} bridges
             eids (->> selectors
                       (map selector->tuple)
                       (partition-all selector-query-chunk-size)
                       (mapcat (fn [chunk]
                                 (r/rescue []
                                   (query legacy-located-aggregate-q
                                          [scope (vec chunk)]))))
                       (keep first)
                       distinct
                       vec)]
         {:retracted (retract-eids! transact eids scope)
          :requested (count selectors)
          :matched   (count eids)
          :scope     scope})))))

(defn retract-node-edges!
  "Retract every cartography edge in `scope` connected to `node-ids`.

   Used after snippet reconciliation removes a form id. Both incoming and
   outgoing edges are removed. `bridges` is injectable for tests."
  ([scope node-ids] (retract-node-edges! scope node-ids (carto-bridges)))
  ([scope node-ids bridges]
   (let [node-ids (vec (distinct (remove nil? node-ids)))]
     (cond
       (empty? node-ids)
       {:retracted 0 :scope scope}

       (nil? bridges)
       {:retracted 0 :reason :kg-bridge-unavailable :scope scope}

       :else
       (try
         (let [{:keys [query transact]} bridges
               inputs [scope node-ids]
               eids   (->> [from-nodes-q to-nodes-q]
                           (mapcat #(query % inputs))
                           (keep first)
                           distinct
                           vec)
               n      (retract-eids! transact eids scope)]
           (cond-> {:retracted n :scope scope}
             (< n (count eids)) (assoc :reason :kg-retract-incomplete)))
         (catch Exception _
           {:retracted 0 :reason :kg-query-failed :scope scope}))))))
