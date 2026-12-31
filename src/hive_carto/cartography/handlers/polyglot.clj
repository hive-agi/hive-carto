;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.polyglot
  "The `scan-polyglot` command: index a scope's NON-Clojure sources into carto.

   A scope-wide index write, so it belongs to the same write-gated family as
   `scan`/`sync`/`auto` — an explicit scope is required, never inferred, and
   the work DISPATCHES rather than running on the caller's thread.

   The engine is probed BEFORE the scope is touched: an absent engine is an
   error envelope naming what to install, not a zero-result scan that reads
   like an empty repository.

   PLAN SYNCHRONOUSLY, EXECUTE ASYNCHRONOUSLY. The four gates are cheap — a
   keyword compare, a stat, a store read, a process probe — and their answers
   are what a caller needs immediately: an unresolvable scope or a missing
   engine must come back as an error envelope, not as a background job that
   fails where nobody is looking. Only the `:index` action is dispatched."
  (:require [hive-carto.cartography.handlers.common :as common]
            [hive-carto.cartography.handlers.polyglot.leg :as leg]
            [hive-carto.cartography.handlers.scan-run :as scan-run]
            [hive-carto.cartography.handlers.scan-state :as sstate]
            [hive-carto.cartography.scan.progress :as progress]
            [malli.core :as m]
            [hive-carto.cartography.scan.polyglot.index :as index]
            [hive-carto.cartography.scan.polyglot.absence :as absence]))

(def unsupported-paths-message
  "Refusal prose for `:paths`, which this tier cannot honour.

   Declared in `ScanPolyglotParams` and REFUSED here, rather than left
   undeclared and dropped: an open arg-schema accepts every key, so a param
   that no handler reads is accepted, discarded, and reported as success —
   three states rendered as two."
  (str "scan-polyglot: :paths is not supported on the polyglot tier. Its unit of "
       "work is a whole project directory (the analyzer port indexes a project-dir, "
       "not a file list), so a path list cannot narrow it. Narrowing would also buy "
       "little: the engine re-index is a small fraction of scan cost, while the "
       "entry embed and edge write — which scale with what the engine FOUND, not "
       "with how it was asked — dominate. Drop :paths and scan the scope, or use "
       "`carto scan :paths [...]` for the Clojure tier, which does honour it."))

(defn report->result
  "Polyglot report -> the result shape the shared lifecycle already speaks.

   `status-view/done-message` prints `:snippets`, `:files` and `:edges`, so a
   polyglot scan renders its completion line through the same renderer as a
   Clojure one instead of showing nulls. The untouched report rides along
   under `:polyglot`, so nothing the tier measured is dropped on the way in.

   A CRASHED provider is a failed read, not a refused relation. It lands in
   `:errors` — one string per crashed provider, carrying its `:reason` — which
   `finalize-scope!*` turns into `:status :error`, and stamps `:degraded
   :providers-crashed` onto the SAME `:degraded` health key the Clojure tier
   writes `:source-only` to. Every provider :absent over source the scope
   holds (`absence/blind-absence`) is a blind read too: its message, naming
   the analyzer and the languages, lands in `:errors`.

   A refused RELATION stays a `:warning` (it named a relation carto
   could-not-read, not a language it could-not-index), so a large repo whose
   engine capped one relation is not reported as a failed scan.

   `:provider-status` is the per-provider row vector, always present, so a
   reader sees each tier's outcome without parsing warning strings."
  [report]
  (let [rows    (index/provider-status-rows report)
        crashed (index/crashed-providers report)
        blind   (absence/blind-absence report)]
    (cond-> {:snippets        (:forms report 0)
             :files           (:files report 0)
             :edges           (:edges-committed report 0)
             :errors          (cond-> (mapv (fn [{:keys [provider reason]}]
                                              (str "polyglot provider "
                                                   (if provider (pr-str provider) "<none>")
                                                   " crashed"
                                                   (when reason (str ": " reason))))
                                            crashed)
                                blind (conj (:message blind)))
             :warnings        (vec (:warnings report))
             :provider-status rows
             :polyglot        report}
      (seq crashed) (assoc :degraded :providers-crashed))))

(defn run-planned-scan!*
  "Boundary: run one PLANNED leg under the shared scope lifecycle.
   Effects only through `deps`.

   deps: {:claim-queued! :scan-running? :seed-running! :finalize-scope!
          :reset-progress! :execute! :terminalize-failed!}

   The claim is what makes a stale dispatch harmless: a cancellation or a
   newer scan id makes it false and this thunk returns without touching the
   index. `seed-running!` is skipped when the claim already moved the scope to
   `:running`, mirroring `scan-run/run-scope!*` — seeding twice would discard
   the scan id the claim just wrote."
  [{:keys [claim-queued! scan-running? seed-running! finalize-scope!
           reset-progress! execute! terminalize-failed!]}
   ctx scan-id]
  (let [pid (:project-id ctx)
        terminal? (atom false)
        claim-refused? (atom false)]
    (try
      (let [claimed? (or (nil? scan-id) (:claimed? (claim-queued! pid scan-id)))]
        (if-not claimed?
          (reset! claim-refused? true)
          (do
            (when-not (scan-running? pid) (seed-running! pid))
            (reset-progress! pid)
            (let [outcome (try {:result (report->result (:report (execute! ctx)))}
                               (catch Exception e {:error (ex-message e)}))]
              (finalize-scope! pid outcome)
              (reset! terminal? true)))))
      (catch Throwable failure
        (when (instance? InterruptedException failure)
          (.interrupt (Thread/currentThread)))
        (throw failure))
      (finally
        (when (and scan-id (not @terminal?) (not @claim-refused?))
          (terminalize-failed! pid scan-id "Scan worker stopped before completion"))))))

(defn handle-scan-polyglot*
  "See `handle-scan-polyglot`. Every collaborator injected, including
   `:submit!` — a test passes a thunk-runner and observes the whole dispatch
   deterministically, with no thread to race.

   deps: {:plan :claim-if-idle! :submit! :run-planned-scan! :execute!
          :terminalize-failed!}"
  [{:keys [plan claim-if-idle! submit! run-planned-scan! execute!
           terminalize-failed!]}
   params]
  (let [{:keys [scope directory mode binary analyzer paths]} (common/normalize-params params)
        target (or scope directory)]
    (if (seq paths)
      (common/error-result unsupported-paths-message)
      (let [ctx (plan {:scope    target
                       :routing  :force
                       :depth    mode
                       :binary   binary
                       :analyzer analyzer})]
        (case (:action ctx)
          :index
          (let [pid (:project-id ctx)
                queued (claim-if-idle! pid (:project-dir ctx))]
            (if-not queued
              (common/text-result
               {:command "scan-polyglot"
                :status  "running"
                :scope   pid
                :message (str "A scan is already in progress for " pid
                              ". Use command='status' to check progress.")})
              (let [scan-id (:scan-id queued)]
                (try
                  (submit! #(run-planned-scan! ctx scan-id))
                  (common/text-result
                   {:command     "scan-polyglot"
                    :status      "started"
                    :scope       pid
                    :project-dir (:project-dir ctx)
                    :scan-id     scan-id
                    :message     (str "Polyglot scan dispatched for " pid
                                      ". Use command='status' to follow its phase.")})
                  (catch Exception e
                    (terminalize-failed! pid scan-id (ex-message e))
                    (common/error-result
                     (str "scan-polyglot: worker submission failed: " (ex-message e))))))))

          :unresolvable
          (common/error-result (str "scan-polyglot: unresolvable scope " (pr-str target)))

          :unavailable
          (common/error-result (:message (execute! ctx)))

          (common/error-result
           (str "scan-polyglot: unexpected plan " (pr-str (:action ctx))
                " for scope " (pr-str target))))))))

(defn- lifecycle-deps
  "Production wiring for the two scope-lifecycle helpers `scan-run` owns."
  []
  {:persist-and-stamp!  sstate/persist-and-stamp!
   :emit-scan-finished! scan-run/emit-scan-finished!})

(defn run-planned-scan!
  "`run-planned-scan!*` over this ns's production collaborators."
  [ctx scan-id]
  (run-planned-scan!*
   {:claim-queued!   sstate/claim-queued!
    :scan-running?   sstate/scan-running?
    :seed-running!   #(scan-run/seed-running!* (lifecycle-deps) %)
    :finalize-scope! #(scan-run/finalize-scope!* (lifecycle-deps) %1 %2)
    :reset-progress! #(progress/reset-progress! % 0)
    :terminalize-failed! sstate/terminalize-failed!
    :execute!        leg/execute!}
   ctx scan-id))

(defn handle-scan-polyglot
  "Index the scope's non-Clojure sources through the polyglot analyzer.

   Shares `polyglot.leg/plan` with `auto`'s polyglot leg — one set of gates,
   resolved once — and differs only in the PROJECTION. An explicit command was
   asked for this work by name, so an unresolvable scope or a missing engine
   is an error envelope naming the fix; `auto` degrades the same plan to a
   skipped tier instead. Routing is `:force` for the same reason: the caller
   already decided, so the baseline is not consulted.

   DISPATCHES: a planned `:index` returns a `:scan-id` immediately and the
   scan runs in the background, reporting its phase into the scope's progress
   slot. Poll it with `command='status'`.

   Params:
     scope | directory  the project to index (required; `scope` wins)
     mode               engine index depth: fast (default), moderate, full
     binary             engine executable override

   Returns {:command :status :scope :project-dir :scan-id :message} on
   dispatch; the scan's own numbers arrive via `status` when it finishes."
  [params]
  (handle-scan-polyglot*
   {:plan              leg/plan
    :claim-if-idle!    sstate/claim-if-idle!
    :submit!           future-call
    :run-planned-scan! run-planned-scan!
    :terminalize-failed! sstate/terminalize-failed!
    :execute!          leg/execute!}
   params))

(defn polyglot-leg!
  "Adapter: MCP params -> a `polyglot.leg/LegRequest` -> the leg's report map.

   Returns a plain MAP, never a text-result: `auto` owns the envelope and
   merges this under :polyglot. All routing lives in `polyglot.leg`; this fn
   only renames the wire's `:mode` to the leg's `:depth`, so the engine's
   index depth is never confused with the tier's routing mode."
  [{:keys [scope mode binary analyzer polyglot-mode only-files]}]
  (leg/run! (cond-> {:scope    scope
                     :routing  (or polyglot-mode :auto)
                     :depth    mode
                     :binary   binary
                     :analyzer analyzer}
              (seq only-files) (assoc :only-files (set only-files)))))

;; =============================================================================
;; Contracts (malli)
;; =============================================================================

(def ScanPolyglotParams
  "The command's accepted params, before `common/normalize-params` folds
   `directory` into `scope`. `analyzer` is the test injection point."
  [:map
   [:scope     {:optional true} [:maybe :string]]
   [:directory {:optional true} [:maybe :string]]
   [:mode      {:optional true} [:maybe :string]]
   [:binary    {:optional true} [:maybe :string]]
   [:analyzer  {:optional true} [:maybe :any]]
   ;; Declared so it is RECOGNISED and refused, never accepted and dropped.
   ;; Same value shape as every other :paths — only the SEMANTICS diverge,
   ;; and that divergence is waived in op-schemas/divergent-param-waivers.
   [:paths     {:optional true} [:maybe [:vector [:maybe :string]]]]])

(m/=> handle-scan-polyglot [:=> [:cat ScanPolyglotParams] :map])

(m/=> handle-scan-polyglot* [:=> [:cat :map ScanPolyglotParams] :map])

(m/=> report->result
      [:=> [:cat [:maybe [:map-of :any :any]]]
       [:map [:snippets :int] [:files :int] [:edges :int]
        [:errors [:sequential :any]]]])

(m/=> run-planned-scan!*
      [:=> [:cat :map [:map [:project-id {:optional true} [:maybe :string]]]
            [:maybe :string]]
       :any])

(m/=> polyglot-leg! [:=> [:cat ScanPolyglotParams] leg/LegReport])
