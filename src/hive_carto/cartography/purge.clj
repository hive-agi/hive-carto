;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.purge
  "Wipe-and-rescan recovery for a carto scope.

   Carto's source of truth is the codebase on disk. Scanning is cheap
   (LSP + structural pass + GPU embed in minutes per project). When the
   carto entry store + KG edges drift from the source — duplicate ids,
   orphan edges, partially-failed writes — the right move is **regenerate
   from source**, not migrate-in-place.

   This ns provides the regenerate operation:

     1. Delete every carto entry in the scope through the registered store.
     2. Retract every KG edge in the scope created by `cartography`
        (single transact, no point-by-point work).
     3. (Caller's responsibility) run `scan/scan-project!` afterwards;
        post-fix scan emits canonical ids + correct edges.

   Safety
   ------
   - Dry-run is the default. Apply requires `:i-mean-it true` per an earlier design decision.
   - Caller should hold a fresh entry-store snapshot + Datahike backup before
     applying — see `~/backups/kg/`.
   - Per-scope: process one scope at a time so blast radius is bounded.
   - Idempotent: running twice on a clean scope is a no-op."
  (:require [hive-dsl.result :as r]
            [hive-spi.log.ports :as log]
            [hive-carto.cartography.slots :as slots]
            [hive-carto.cartography.vectordb-facade :as vectordb]
            [hive-carto.cartography.staleness.stat-cache :as stat-cache]
            [hive-carto.cartography.scan.cutoff :as scan-cutoff]))

(defn- assert-i-mean-it!
  "Throw unless `i-mean-it?` is the explicit boolean `true`. Per an earlier design decision — destruction needs explicit, loud,
   guarded consent."
  [i-mean-it?]
  (when-not (true? i-mean-it?)
    (throw (ex-info
             "Refusing to purge carto scope without :i-mean-it true.
              Pass :i-mean-it true to proceed; default is dry-run."
             {:guard :i-mean-it}))))

;; =============================================================================
;; Registered-store delete
;; =============================================================================

(defn- delete-carto-entries!
  "Delete identified carto entries through the registered store."
  [ids]
  (r/rescue {:requested (count ids)
             :deleted 0
             :deleted-ids []
             :failed [{:error :delete-failed}]}
    (vectordb/delete-entries! ids)))

;; =============================================================================
;; KG bulk retract — every edge in scope created by cartography
;; =============================================================================

(defn- count-carto-edges
  "Count carto-emitted edges in `scope`. Read-only against the :carto slot."
  [scope]
  (or (ffirst (slots/query :carto
                           '[:find (count ?e)
                             :in $ ?scope
                             :where
                             [?e :kg-edge/scope ?scope]
                             [?e :kg-edge/created-by "cartography"]]
                           [scope]))
      0))

(defn- retract-carto-edges!
  "Retract every kg-edge whose `:kg-edge/scope = scope` and
   `:kg-edge/created-by = \"cartography\"`. Chunked to keep tx size bounded."
  [scope]
  ;; Carto purge targets the :carto slot — symmetric with scan.clj writes.
  (if-not (and (slots/available? :query) (slots/available? :transact!))
    {:applied 0 :reason :kg-conn-unavailable}
    (let [eids (->> (slots/query :carto
                                 '[:find ?e
                                   :in $ ?scope
                                   :where
                                   [?e :kg-edge/scope ?scope]
                                   [?e :kg-edge/created-by "cartography"]]
                                 [scope])
                    (mapv first))
          chunks   (partition-all 1000 eids)
          n-chunks (count chunks)]
      (doseq [[i chunk] (map-indexed vector chunks)]
        (log/info "carto/purge: KG retract chunk" (inc i) "of" n-chunks
                  "—" (count chunk) "edges")
        (slots/transact! :carto (mapv #(vector :db/retractEntity %) chunk)))
      {:applied 1 :retracted (count eids) :tx-chunks n-chunks})))

;; =============================================================================
;; Public entrypoint
;; =============================================================================

(defn- delete-scope-entries!
  "Delete SCOPE's ENTRY-IDS, then, whatever the delete answered, drop the
   scope's stored-hash snapshots and its early-cutoff checkpoints: what they
   vouched for is gone."
  [scope entry-ids]
  (try (delete-carto-entries! entry-ids)
       (finally (stat-cache/drop-scope! scope)
                (scan-cutoff/forget-project! scope))))

(defn purge-scope!
  "Wipe carto entries + KG edges for `scope`. Caller MUST run
   `scan/scan-project!` afterwards to repopulate.

   Args:
     scope        — project-id string (e.g. \"hive-knowledge\")
     :i-mean-it   — explicit boolean true to apply (default false ⇒ dry-run)

   Default mode is dry-run — returns counts of what would be deleted
   without touching anything.

   The entries are enumerated ids only, every one of them (`:limit :all`,
   page by page where the store can page). The old single 500000-row read
   carried every payload, missed the read deadline on a large store, and
   silently left a larger scope's remainder behind.

   When `:i-mean-it true`:
     1. Delete every carto entry tagged with this scope's project-id.
     2. Retract every KG edge in this scope whose `:created-by` is
        \"cartography\" (single Datalog query + chunked transact).
     3. Drop the staleness layer's stored-hash snapshots of the scope
        (`stat-cache/drop-scope!`): the purge deleted its hash rows in every
        tier, so no staleness answer nor early cutoff may stand on them.
     4. Return summary; caller runs scan-project! to repopulate."
  [scope & {:keys [i-mean-it]}]
  (let [edge-count (count-carto-edges scope)
        entries (vectordb/query-entries :tags ["carto"]
                                        :project-id scope
                                        :limit :all
                                        :output-fields ["id"])
        entry-ids (into [] (comp (keep :id) (distinct)) entries)
        entry-count (count entry-ids)]
    (if i-mean-it
      (do (assert-i-mean-it! i-mean-it)
          (let [store-r (delete-scope-entries! scope entry-ids)
                kg-r    (retract-carto-edges! scope)]
            {:dry-run? false
             :scope    scope
             :before   {:carto-entries entry-count :kg-edges edge-count}
             :store    store-r
             :kg       kg-r
             :next-step (str "Run "
                              "(hive-carto.cartography.scan/scan-project! {:scope \""
                              scope "\"}) to repopulate.")}))
      {:dry-run? true
       :scope    scope
       :would-purge {:carto-entries entry-count :kg-edges edge-count}
       :next-step "Pass :i-mean-it true to apply."})))
