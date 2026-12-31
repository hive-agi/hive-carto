;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.core
  "Core carto handlers: scan, status, ns, fn, impact, stale, sync,
   carto-editing-status. Also owns the async scan-state atom and its
   KG-backend-backed persistence (survives JVM restarts).

   Carto operates two stores by design:
     - Snippets (forms + embeddings + semantic-grep) → :carto memory slot
       (typically qdrant via hive-qdrant addon)
     - Code graph + scan-state → KG backend (datahike default;
       datalevin/datascript supported via :services.kg.backend config)

   Scan-state is plain metadata — no embeddings — so it lives on the KG
   side. Previously persisted via carto-facade against the :carto slot,
   which made carto-state evaporate whenever qdrant was unavailable
   (catchup `:readiness empty` despite intact KG edges). See schema attrs
   in hive-carto.cartography.scan-state."
  (:require [hive-dsl.result :as r]
            [hive-carto.cartography.handlers.scope-expand :as scope-expand]
            [hive-carto.cartography.handlers.backend-verify :as bv]
            [hive-carto.cartography.handlers.scan-state :as sstate]
            [hive-carto.cartography.handlers.sync-reconcile :as sync-reconcile]
            [hive-carto.cartography.handlers.queries :as queries]
            [hive-carto.cartography.handlers.admin :as admin]
            [hive-carto.cartography.handlers.sync :as sync]
            [hive-carto.cartography.handlers.scan-run :as scan-run]
            [hive-carto.cartography.config :as carto-config]
            [hive-carto.cartography.handlers.polyglot.leg :as leg]
            [hive-carto.cartography.handlers.polyglot.background :as pg-bg]
            [hive-carto.cartography.handlers.polyglot :as polyglot]))

;; =============================================================================
;; Symbol Resolution (lazy — no compile-time coupling to hive-mcp)
;; =============================================================================

(defn- resolve-fn
  "Resolve a symbol via requiring-resolve. Returns the var's fn or nil."
  [sym]
  (r/rescue nil (requiring-resolve sym)))

(sstate/install-resolver! #'resolve-fn)

;; =============================================================================
;; Async Scan State
;;
;; `scan-state` is an in-memory atom mirrored to the KG backend via
;; :carto.scan-state/* attrs (project-id is :db.unique/identity). On every
;; transition (started/finished/error), we upsert one entity per project-id
;; with content = (pr-str state-map). On hydrate (snapshot/status read after
;; JVM restart) we fall back to the persisted entity.
;; =============================================================================

(def scan-state
  "Re-export: the scan-state atom lives in handlers.scan-state (same object)."
  sstate/scan-state)  ;; {project-id -> {:status :running/:done/:error, :started-at, :result, :error}}

;; -----------------------------------------------------------------------------
;; Persist / Hydrate — testable forms (stub injected) + production wrappers
;; -----------------------------------------------------------------------------

(def persist-state!*
  "Re-export of scan-state/persist-state!*."
  #'sstate/persist-state!*)

(def hydrate-state!*
  "Re-export of scan-state/hydrate-state!*."
  #'sstate/hydrate-state!*)

(def resolve-scan-state-kg-fns
  "Re-export of scan-state/resolve-scan-state-kg-fns (kg-stub-test seam)."
  #'sstate/resolve-scan-state-kg-fns)

(defn- emit-scan-finished!
  "See scan-run/emit-scan-finished!. Core defn so tests can intercept."
  [project-id state-map]
  (scan-run/emit-scan-finished! project-id state-map))

(def ^:private scan-running?
  "Re-export of scan-state/scan-running?."
  #'sstate/scan-running?)

(def ^:private scan-in-flight?
  "Re-export of scan-state/scan-in-flight?."
  #'sstate/scan-in-flight?)

(def ^:private mark-scheduled!
  "Re-export of scan-state/mark-scheduled!."
  #'sstate/mark-scheduled!)

(def ^:private queue-active?
  "Re-export of scan-state/queue-active?."
  #'sstate/queue-active?)

(def ^:private mark-queue-position!
  "Re-export of scan-state/mark-queue-position!."
  #'sstate/mark-queue-position!)

(def ^:private claim-queued!
  "Re-export of scan-state/claim-queued!."
  #'sstate/claim-queued!)

(def ^:private fail-queued!
  "Re-export of scan-state/fail-queued!."
  #'sstate/fail-queued!)

(def ^:private mark-fanned-out!
  "Re-export of scan-state/mark-fanned-out!."
  #'sstate/mark-fanned-out!)

(def scan-state-snapshot
  "Re-export of scan-state/scan-state-snapshot (tools + catchup entry)."
  #'sstate/scan-state-snapshot)

;; =============================================================================
;; Helpers
;; =============================================================================

;; -----------------------------------------------------------------------------
;; Degraded-mode flag — surfaced when sentinel/registry diverge but strict-mode?
;; is off (carto-persistence-fix follow-up: kill the silent nil-mask). Read by
;; carto-editing-status / catchup carto-status block so operators see the bad
;; state instead of inferring it from empty results.
;;
;; Shape: {:project-id <pid>
;;         :tag        :carto/store-unavailable | :carto/backend-mismatch
;;         :sentinel   <kw>     :active <kw|nil>
;;         :reason     "human-readable message"
;;         :detected-at <epoch-ms>}
;; -----------------------------------------------------------------------------

(def degraded-state
  "Re-export: the degraded-mode atom lives in backend-verify."
  bv/degraded-state)

(def degraded?
  "Re-export of backend-verify/degraded?."
  #'bv/degraded?)

(def clear-degraded-state!
  "Re-export of backend-verify/clear-degraded-state!."
  #'bv/clear-degraded-state!)

(defn verify-carto-backend!
  "Sentinel<->registry pre-flight; see backend-verify/verify-carto-backend!.
   Held as a core defn (not an alias) so the injected `resolve-fn` reads this
   ns's var at call time — tests intercept it via with-redefs."
  [project-id]
  (bv/verify-carto-backend! resolve-fn project-id))

(defn verify-carto-startup!
  "Startup blanket check; see backend-verify/verify-carto-startup!.
   Core defn for the same redef-seam reason as verify-carto-backend!."
  ([] (bv/verify-carto-startup! resolve-fn))
  ([project-id] (bv/verify-carto-startup! resolve-fn project-id)))

;; =============================================================================
;; Command Handlers
;; =============================================================================

;; -----------------------------------------------------------------------------
;; Per-scope lifecycle helpers
;;
;; `seed-running!` / `finalize-scope!` / `run-scope!` own the scan-state
;; bookkeeping for a single project-id. Factored out so the single-scope
;; and multi-scope (`:scopes`) paths share one source of truth for status
;; transitions, persistence, and event emission.
;; -----------------------------------------------------------------------------

;; -----------------------------------------------------------------------------
;; Persist dispatch — direct call against the :carto slot (Datalevin LMDB).
;;
;; Storage Migration Phase 1.5 — the konserve `.ksv.new -> .ksv` rename race
;; that motivated `hive-weave.serializer` only existed under datahike+konserve.
;; LMDB serializes writers internally (single-writer transactor + MVCC reads),
;; so the FIFO lane and 5s safe-future timeout are dead weight on the :carto
;; path. Failure paths still stamp `:last-persist-error` so catchup surfaces
;; the degraded write — observability survives the simplification.
;; -----------------------------------------------------------------------------

(defn- persist-state!
  "Redef-seam wrapper over scan-state/persist-state! — tests stall the
   persist by rebinding THIS var; persist-and-stamp! reads it at call time."
  [project-id state-map]
  (sstate/persist-state! project-id state-map))

(defn- persist-and-stamp!
  "scan-state/persist-and-stamp!* threaded through this ns's persist-state!
   var so with-redefs interception keeps working."
  [project-id state-map]
  (sstate/persist-and-stamp!* persist-state! project-id state-map))

(defn- seed-running!
  "See scan-run/seed-running!*; threads this ns's persist-and-stamp! var."
  [project-id]
  (scan-run/seed-running!* {:persist-and-stamp! persist-and-stamp!} project-id))

(defn- finalize-scope!
  "See scan-run/finalize-scope!*; threads this ns's persist + emit vars."
  [project-id outcome]
  (scan-run/finalize-scope!* {:persist-and-stamp!  persist-and-stamp!
                              :emit-scan-finished! emit-scan-finished!}
                             project-id outcome))

(defn delta-gate
  "Per-scope pre-scan admission gate; see scan-run/delta-gate*. Core defn so
   with-redefs can disable or stub the gate in tests."
  [project-id opts]
  (scan-run/delta-gate* {:probe-fn scan-run/probe-delta} project-id opts))

(declare reconcile-changed-files!)

(defn run-scope!
  "See scan-run/run-scope!*. Core defn threading this ns's lifecycle vars
   so with-redefs interception keeps working. :incremental! routes a
   warm-stale verdict through the sync flow (changed files only).
   :record-worktree! records a worktree's main checkout when its scan
   starts; :retire-report! runs the sync's dead-worktree retirement
   (`sync/retire-report!`) for a direct or forced scan as well."
  ([project-id] (run-scope! project-id nil))
  ([project-id opts]
   (scan-run/run-scope!* {:scan-running?    scan-running?
                          :seed-running!    seed-running!
                          :finalize-scope!  finalize-scope!
                          :delta-gate       delta-gate
                          :record-worktree! (fn [pid]
                                              (scan-run/record-worktree!*
                                               {:resolve-scope      carto-config/resolve-scan-scope
                                                :persist-and-stamp! persist-and-stamp!}
                                               pid))
                          :retire-report!   (fn [pid]
                                              (let [{:keys [project-id project-dir]}
                                                    (carto-config/resolve-scan-scope pid)]
                                                (sync/retire-report! project-id project-dir)))
                          :incremental!     (fn [pid]
                                              (sync/sync-scope!*
                                               {:emit-fin                 emit-scan-finished!
                                                :reconcile-changed-files! reconcile-changed-files!}
                                               {:scope pid}))}
                         project-id opts)))

(defn run-scopes!
  "See scan-run/run-scopes!*. Core defn so tests can redef the whole loop."
  ([project-ids] (run-scopes! project-ids nil))
  ([project-ids opts]
   (scan-run/run-scopes!* {:run-scope! run-scope!} project-ids opts)))

(def ^:private resolve-scope-list
  "Re-export of scan-run/resolve-scope-list."
  #'scan-run/resolve-scope-list)

;; -----------------------------------------------------------------------------
;; Workspace expansion — a workspace scope (e.g. /home/charlie/PP/hive with
;; `:type :workspace` in .hive-project.edn) has no top-level src/. Each child
;; project owns its own source roots. Scanning the workspace directly hits
;; LSP path-resolution bugs (ns→<scope>/src/<ns> assumes a single root) and
;; produces 0-form scans with ghost-path errors. Solution: detect workspace
;; scopes and fan-out to descendants via the project tree.
;; -----------------------------------------------------------------------------

(defn- expand-scope-list
  "Map scope-expand/expand-workspace-scope across a scope list, de-dupe.
   Held as a core var (not an alias) so tests can redef the fan-out seam."
  [scopes]
  (into [] (comp (mapcat scope-expand/expand-workspace-scope) (distinct)) scopes))

(defn- run-scan-async!
  "See scan-run/run-scan-async!*. Core defn threading every redef-able
   collaborator from this ns's vars."
  ([raw-list] (run-scan-async! raw-list nil))
  ([raw-list opts]
   (scan-run/run-scan-async!* {:expand-scope-list     expand-scope-list
                               :scan-in-flight?       scan-in-flight?
                               :queue-active?         queue-active?
                               :mark-scheduled!       mark-scheduled!
                               :mark-queue-position!  mark-queue-position!
                               :claim-queued!         claim-queued!
                               :fail-queued!          fail-queued!
                               :mark-fanned-out!      mark-fanned-out!
                               :verify-carto-backend! verify-carto-backend!
                               :seed-running!         seed-running!
                               :await-headroom!       (fn [pid]
                                                        (scan-run/await-heap-headroom!
                                                         pid (carto-config/heap-watermarks)
                                                         (carto-config/heap-wait-max-ms)))
                               :run-scopes!           run-scopes!}
                              raw-list opts)))

(defn- dispatch-worktree-polyglot!
  "Dispatch the polyglot leg for `scope` when it is a linked worktree, else
   nil. A worktree's delta is mixed-language by nature, and `scan` is the
   verb a caller reaches for on one, so the non-Clojure files of the delta
   ride the same command, in the background (`polyglot.background`), under
   the worktree's own key. A plain scope keeps `scan` Clojure-only; `auto`
   covers both tiers there."
  [scope params]
  (when (:worktree (carto-config/resolve-scan-scope scope))
    (pg-bg/dispatch-leg!
     (fn [p] (r/rescue {:strategy :none :reason :leg-failed}
               (polyglot/polyglot-leg! p)))
     (assoc params
            :scope scope
            :polyglot-mode (leg/->routing (:polyglot params))))))

(defn handle-scan
  "Fire-and-forget async scan; see scan-run/handle-scan*. A linked worktree
   scope also dispatches its polyglot leg (`dispatch-worktree-polyglot!`)."
  [params]
  (scan-run/handle-scan* {:resolve-scope-list resolve-scope-list
                          :scan-in-flight?    scan-in-flight?
                          :mark-scheduled!    mark-scheduled!
                          :run-scan-async!    run-scan-async!
                          :submit!            future-call
                          :dispatch-polyglot! dispatch-worktree-polyglot!}
                         params))

(def handle-ns
  "Re-export of queries/handle-ns."
  #'queries/handle-ns)

(def handle-fn
  "Re-export of queries/handle-fn."
  #'queries/handle-fn)

(def handle-impact
  "Re-export of queries/handle-impact."
  #'queries/handle-impact)

(def handle-status
  "Re-export of queries/handle-status."
  #'queries/handle-status)

(def clear-scan-state!
  "Re-export of scan-state/clear-scan-state! (scan-layer bridge entry)."
  #'sstate/clear-scan-state!)

(def reconcile-orphan-scan-states!
  "Re-export of scan-state/reconcile-orphan-scan-states! (carto-init hook entry)."
  #'sstate/reconcile-orphan-scan-states!)

(def handle-cancel
  "Re-export of admin/handle-cancel."
  #'admin/handle-cancel)

(def handle-reset-scope
  "Re-export of admin/handle-reset-scope."
  #'admin/handle-reset-scope)

(def handle-stale
  "Re-export of queries/handle-stale."
  #'queries/handle-stale)

;; =============================================================================
;; Incremental live-file reconciliation
;; =============================================================================

(def reconcile-changed-files!*
  "Re-export of sync-reconcile/reconcile-changed-files!*."
  #'sync-reconcile/reconcile-changed-files!*)

(def reconcile-changed-files!
  "Re-export of sync-reconcile/reconcile-changed-files!."
  #'sync-reconcile/reconcile-changed-files!)

(defn handle-sync
  "Incremental sync; see sync/handle-sync*. Core defn threads this ns's
   emit-scan-finished! + reconcile-changed-files! vars so test interception
   keeps working, plus the scan lifecycle seams the :async path stamps
   scan-state through."
  [params]
  (sync/handle-sync* {:emit-fin                 emit-scan-finished!
                      :reconcile-changed-files! reconcile-changed-files!
                      :seed-running!            seed-running!
                      :finalize-scope!          finalize-scope!
                      :scan-in-flight?          scan-in-flight?
                      :submit!                  future-call}
                     params))

(def handle-carto-editing-status
  "Re-export of queries/handle-carto-editing-status."
  #'queries/handle-carto-editing-status)
