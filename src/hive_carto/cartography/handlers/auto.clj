;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.auto
  "Boundary handler for the `auto` codebase-map command.

   Routes a scope to the cheapest valid indexing strategy:
     :cold        → full scan (no baseline to diff against)
     :warm-stale  → incremental sync (only changed files re-parsed)
     :warm-fresh  → no-op (everything up to date)

   CPPB role: thin Boundary. All decision logic lives in `baseline/classify`
   (Promote, pure). This handler only translates the strategy into existing
   handler invocations and wraps the response.

   Existing `scan` and `sync` commands remain available for callers that
   want to force a specific strategy (e.g. force-rescan via `:paths`)."
  (:require [hive-carto.cartography.baseline :as baseline]
            [hive-carto.cartography.handlers.common :refer [text-result merge-payload]]
            [hive-carto.cartography.handlers.core :as core]
            [hive-carto.cartography.handlers.polyglot :as polyglot]
            [hive-carto.cartography.handlers.polyglot.leg :as leg]
            [hive-carto.cartography.handlers.scope-expand :as scope-expand]
            [hive-carto.cartography.parser-pool.lifecycle :as pool-lifecycle]
            [hive-dsl.result :refer [rescue]]
            [malli.core :as m]
            [hive-carto.cartography.handlers.polyglot.background :as pg-bg]))

;; =============================================================================
;; Response Shaping
;; =============================================================================

(defn- annotate
  "Tag the underlying handler response with the strategy that produced it,
   so callers can distinguish 'auto picked scan' from 'auto picked sync'.

   text-result returns {:type \"text\" :text <json-string>} — we wrap a fresh
   text-result rather than mutating the inner JSON, since downstream consumers
   read :text as opaque payload anyway. The :strategy field is surfaced at the
   outer envelope for telemetry and tests."
  [strategy resp]
  (assoc resp :strategy strategy))

(defn- noop-response
  "Build the warm-fresh response — nothing to do."
  [{:keys [scope baseline] :as _descriptor}]
  (annotate :warm-fresh
            (text-result {:command  "auto"
                          :strategy "warm-fresh"
                          :scope    scope
                          :baseline baseline
                          :message  (str "Scope up to date — " baseline
                                         " files tracked, no changes detected.")})))

(defn- polyglot-leg
  "Run the polyglot tier, degrading to a data explanation on ANY failure.

   The rescue is the point: `auto`'s contract is that it indexes what it can.
   An engine that segfaults, a scope whose permissions changed, a provider
   returning garbage — none of those may take down the Clojure leg that
   already did its work."
  [params]
  (rescue {:strategy :none :reason :leg-failed}
    (polyglot/polyglot-leg!
     (assoc params :polyglot-mode (leg/->routing (:polyglot params))))))

;; =============================================================================
;; Strategy Dispatch
;; =============================================================================

(defmulti ^:private dispatch
  "Strategy → handler invocation. Closed set: see baseline/strategies."
  (fn [descriptor _params] (:strategy descriptor)))

(defmethod dispatch :cold
  [_descriptor params]
  ;; Warm the parser pool while LSP resolves so Phase-1 starts hot.
  (pool-lifecycle/ensure-started!)
  (annotate :cold (core/handle-scan params)))

(def ^:private auto-call-budget-ms
  "The share of the 120 s MCP call bound `auto` may spend syncing inline.
   Override: CARTO_AUTO_INLINE_BUDGET_MS."
  (or (rescue nil (some-> (System/getenv "CARTO_AUTO_INLINE_BUDGET_MS") parse-long))
      60000))

(def ^:private per-file-sync-ms
  "Conservative wall cost of one changed file through the incremental route
   (kondo + parse + embed + edges + reconcile), for `expected-sync-ms`.
   Override: CARTO_AUTO_PER_FILE_MS."
  (or (rescue nil (some-> (System/getenv "CARTO_AUTO_PER_FILE_MS") parse-long))
      1500))

(defn expected-sync-ms
  "Pure estimate of an incremental sync's wall time from the classify
   descriptor: fixed overhead (staleness walk, source-path sync, universe
   hygiene) plus a per-file cost over :stale + :deleted + forced :paths."
  [{:keys [stale deleted]} {:keys [paths]} per-file-ms]
  (+ 5000 (* (long per-file-ms)
             (+ (long (or stale 0)) (long (or deleted 0)) (count paths)))))

(defn background-sync?
  "True when `auto` should DISPATCH the warm-stale sync and answer its id at
   once instead of running it on the caller's thread: the caller asked for
   it (:background), or the estimate exceeds the inline budget. Before this,
   a scope whose sync needs more than the 120 s call bound failed every
   `auto` by construction (CARTO-SCAN-LATENCY, an earlier bug report)."
  [descriptor params budget-ms per-file-ms]
  (boolean (or (:background params)
               (> (expected-sync-ms descriptor params per-file-ms) (long budget-ms)))))

(defmethod dispatch :warm-stale
  [descriptor params]
  (let [bg? (background-sync? descriptor params auto-call-budget-ms per-file-sync-ms)]
    (cond-> (annotate :warm-stale (core/handle-sync (cond-> params bg? (assoc :background true))))
      bg? (assoc :async true
                 :expected-ms (expected-sync-ms descriptor params per-file-sync-ms)))))

(defmethod dispatch :warm-fresh
  [descriptor _params]
  (noop-response descriptor))

(defmethod dispatch :default
  [{:keys [strategy scope]} _params]
  (text-result {:command "auto"
                :error   (str "Unknown strategy " strategy " for scope " scope)}))

;; =============================================================================
;; Public Boundary
;; =============================================================================

(declare handle-auto handle-auto-scope)

(defn run-member!
  "Index ONE member of a workspace fan-out, both tiers, on the CALLER's thread.

   The polyglot leg runs inline (`polyglot-leg`) rather than through the
   background dispatcher: the fan-out already runs off the request thread, and
   running members one at a time keeps a workspace of N services from putting
   N engine indexes on the lane at once. Never throws."
  [params member]
  (rescue {:scope member :error :member-failed}
    (let [p          (assoc params :scope member)
          descriptor (baseline/classify-scope {:scope member})
          clj        (dispatch descriptor p)
          pg         (polyglot-leg (assoc p :polyglot-mode (leg/->routing (:polyglot p))))]
      {:scope    member
       :strategy (:strategy clj)
       :polyglot (select-keys pg [:strategy :status :reason :forms :files])})))

(defonce ^:private workspace-runs
  ;; workspace scope -> {:members [..] :done [..] :started-at ms :finished-at ms?}
  (atom {}))

(defn workspace-run-status
  "The latest fan-out run for workspace `scope`, or nil."
  [scope]
  (get @workspace-runs scope))

(defn- fan-out-workspace!
  "Start (or report) the background fan-out of `auto` over `members`.

   One run per workspace at a time: a second `auto` while one is in flight
   answers its progress instead of starting another pass over the same
   services. Members run serially through `run!` ((fn [params member] -> row),
   `run-member!` in production)."
  [run! params scope members]
  (let [now  (System/currentTimeMillis)
        run  {:members members :done [] :started-at now}
        [before _] (swap-vals! workspace-runs
                               (fn [m] (if (and (get m scope) (nil? (:finished-at (get m scope))))
                                         m
                                         (assoc m scope run))))
        live (get before scope)]
    (if (and live (nil? (:finished-at live)))
      (annotate :workspace
                (text-result {:command  "auto"
                              :strategy "workspace"
                              :status   "running"
                              :scope    scope
                              :members  (:members live)
                              :done     (mapv :scope (:done live))
                              :message  (str "A workspace fan-out is already running for " scope
                                             " (" (count (:done live)) "/" (count (:members live))
                                             " members done).")}))
      (do
        (future
          (doseq [m members]
            (let [row (run! params m)]
              (swap! workspace-runs update-in [scope :done] conj row)))
          (swap! workspace-runs assoc-in [scope :finished-at] (System/currentTimeMillis)))
        (annotate :workspace
                  (text-result {:command  "auto"
                                :strategy "workspace"
                                :status   "started"
                                :scope    scope
                                :members  members
                                :message  (str scope " is a workspace: indexing its "
                                               (count members) " member project(s) one at a time,"
                                               " each under its own scope. Re-run auto on "
                                               scope " to follow progress.")}))))))

(defn handle-auto
  "Auto-route a scope to scan/sync/noop based on baseline state, across BOTH
   indexing tiers.

   A repository is a mixture of languages, so one index command covers the
   mixture: the Clojure leg routes on `baseline/classify-scope` exactly as
   before, and the polyglot leg routes independently on
   `baseline.polyglot/classify-scope`. They are separate because their
   staleness is separate: a changed `.go` file does not make the Clojure
   index stale, and neither leg's verdict may gate the other's work.

   The polyglot leg is DISPATCHED (`polyglot.background/dispatch-leg!`), not
   run on the caller's thread: on a large non-Clojure tree its baseline walk
   and engine index alone exceed the 120 s call bound. `auto` returns its
   scan-id under :polyglot; `command='status'` reports the leg under
   :polyglot-leg. A :polyglot \"off\" leg is answered inline.

   Params:
     :scope    - single project-id or absolute path.
     :paths    - optional. When supplied, treats the scope as :warm-stale and
                 forwards the paths to handle-sync as forced rescan targets.
                 Clojure leg only.
     :polyglot - \"auto\" (default) | \"force\" | \"off\". See
                 `handlers.polyglot/polyglot-leg!`.

   Response shape (text-result):
     {:command  \"auto\"
      :strategy \"cold\" | \"warm-stale\" | \"warm-fresh\"
      :scope    str
      :polyglot {:strategy :dispatched :status \"started\"|\"running\" :scan-id ..}
                | {:strategy :off}
      ...}     ; passthrough fields from underlying scan/sync handler

   The outer Clojure map also carries :strategy as a keyword for callers
   that consume the handler programmatically (tests, in-process Clojure).

   WORKSPACES. A scope whose `.hive-project.edn` declares a container
   (`:type :workspace` / `:project-type :umbrella`) holds projects, not code.
   `auto` on it FANS OUT: every member project (`scope-expand/workspace-members`,
   any language) is indexed under its OWN scope, serially, in the background,
   and the answer carries `:strategy :workspace` with the member list. Nothing
   is indexed under the workspace's scope, so members can never share a qn
   there. `:paths` opts out of the fan-out (it names files, not projects)."
  [{:keys [scope paths] :as params}]
  (if-let [members (when-not (seq paths)
                     (rescue nil (scope-expand/workspace-members scope)))]
    (fan-out-workspace! run-member! params scope members)
    (handle-auto-scope params)))

(defn- handle-auto-scope
  "`handle-auto` for one non-workspace scope."
  [{:keys [scope paths] :as params}]
  (let [descriptor (baseline/classify-scope {:scope scope})
        forced?    (boolean (seq paths))
        descriptor (if (and forced? (not (baseline/cold? descriptor)))
                     (assoc descriptor :strategy :warm-stale)
                     descriptor)
        clj-resp   (dispatch descriptor params)
        pg-leg     (pg-bg/dispatch-leg!
                    polyglot-leg
                    (assoc params :polyglot-mode (leg/->routing (:polyglot params))))]
    (-> (merge-payload clj-resp {:polyglot pg-leg})
        (assoc :strategy (:strategy clj-resp)
               :polyglot pg-leg))))

;; =============================================================================
;; Contracts (malli)
;; =============================================================================

(def AutoParams
  "`auto`'s accepted params. `:polyglot` is the tier routing, coerced through
   `polyglot.leg/->routing`, so every wire spelling is admitted here."
  [:map
   [:scope    {:optional true} [:maybe :string]]
   [:paths    {:optional true} [:maybe [:sequential :string]]]
   [:polyglot {:optional true} :any]])

(def AutoResult
  "The MCP text envelope, plus the two fields `auto` surfaces on the outer
   Clojure map for programmatic callers: the Clojure leg's strategy and the
   polyglot leg's report."
  [:map
   [:type :string]
   [:text :string]
   [:strategy {:optional true} [:maybe :keyword]]
   [:polyglot {:optional true} :map]])

(m/=> handle-auto [:=> [:cat AutoParams] AutoResult])
