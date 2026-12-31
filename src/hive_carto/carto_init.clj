;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-init
  "Cartography addon constructor and lifecycle for the `hive.carto` IAddon.

   Surface owned here:
     - the `carto` tool (cartography.tools/tool-defs)
     - the `code carto <cmd>` subdomain contributed to the consolidated `code`
       tool (schema-extensions + command handler)
     - carto op-arg malli schemas (op-schemas install!/uninstall!)
     - carto scan-state KG schema (durable scan-state)
     - carto post-init hooks (editing events/interceptors/propagation, startup
       verify, detector scheduler, reconcilers, datalog addon, preload)

   The constructor is discovered from META-INF/hive-addons/hive-carto.edn.
   Runtime services arrive through :runtime/ports; this namespace never names
   or resolves a concrete host implementation.

   Thread-safe, idempotent. Graceful degradation — missing host seams are
   logged, never fatal."
  (:require [hive-carto.resolve :as lazy]
            [hive-spi.log.ports :as log]
            [hive-addon.protocol :as proto]
            [hive-carto.cartography.tools :as carto-tools]
            [hive-carto.cartography.op-schemas :as op-schemas]
            [hive-carto.cartography.scan-state :as carto-scan-state]
            [hive-carto.cartography.handlers.datalog :as datalog]
            [hive-carto.runtime.ports :as ports]
            [hive-dsl.result :as r]
            [malli.core :as m]))

;; =============================================================================
;; Resolution helper
;; =============================================================================

(def ^:private try-resolve
  "Re-export of `hive-carto.resolve/try-resolve`.

   Was `(catch Exception _ nil)`, which does NOT catch the
   NoClassDefFoundError `requiring-resolve` throws when an optional
   namespace's transitive deps are absent — so the helper broke its own
   never-throws contract in exactly the case it exists for."
  #'lazy/try-resolve)

;; =============================================================================
;; code-tool `carto` subdomain contribution
;; =============================================================================

(def ^:private code-schema-ext
  "Carto editing/scan params contributed to the consolidated `code` tool:
   the carto tool-def's own inputSchema properties minus the FOSS code-tool
   core keys. Merged into the code tool via the IAddon schema-extensions seam."
  (let [foss-names #{"command" "code" "symbol" "prefix" "pattern" "mode"
                     "session_name" "name" "port" "host" "timeout" "project_dir"
                     "repl_type" "file_path" "line" "template" "file" "path"
                     "namespace" "function" "query" "depth" "limit"}
        ;; carto's op-schema props are keyword-keyed while a few hand-defined
        ;; params ("command"/"timeout"/…) are string-keyed; deny BOTH variants
        ;; so a FOSS-core param is excluded regardless of its key type.
        foss-core  (into #{} (mapcat (fn [n] [n (keyword n)])) foss-names)]
    (apply dissoc (get-in carto-tools/tool-def [:inputSchema :properties] {})
           foss-core)))

(defn- strip-carto-prefix
  "Drop the `carto ` subdomain prefix from a `code carto <cmd>` command,
   yielding the bare carto subcommand."
  [cmd]
  (let [s (str cmd)]
    (if (and (>= (count s) 6) (= "carto " (subs s 0 6)))
      (subs s 6)
      s)))

(defn- build-code-contributions
  "Contribute the `carto` subdomain to the consolidated `code` tool:
   `code carto <cmd>` strips the prefix and forwards to the cartography tool
   dispatcher. The carto param schema is contributed separately via
   `code-schema-ext` in `schema-extensions`.

   The description says the params are accepted because the CLIENT may not
   list them. hive-mcp advertises the merged schema (registry
   `get-advertised-tools`), but bb-mcp's compact mode republishes only the
   shared params with `additionalProperties: true`, so a client reading the
   schema alone sees no `scope`, `qn` or `new-body` and concludes the write
   commands are unreachable. They are reachable; the schema is abridged, not
   restrictive. Measured 2026-09-20 after an agent routed around the tool and
   drove the dispatcher over the live nREPL instead."
  []
  {"carto" {:handler     (fn [params]
                           ((:handler carto-tools/tool-def)
                            (assoc params :command (strip-carto-prefix (:command params)))))
            :description (str "Cartography — structural code-as-data editing & navigation: "
                              "read-form, write-form, insert-form, delete-form, ns-edit, "
                              "refactor-tx, rewrite, extract-namespace, rename-symbol, "
                              "scan/sync, carto_search, action_plan/commit, … "
                              "Use `code carto help` to list all. "
                              "EVERY carto param (scope, qn, new-body, preview?, ops, …) is "
                              "accepted even when the tool schema does not list it: a compact "
                              "client schema is abridged, not restrictive, so pass params "
                              "normally. `code carto describe of:<command>` names them.")}})

;; =============================================================================
;; L1: Addon record (reify IAddon)
;; =============================================================================

(declare run-post-init-hooks! step-verify-hooks)

(defn- make-addon
  "Create the cartography IAddon around constructor-time config."
  [constructor-config]
  (let [state (atom {:initialized? false})]
    (reify
        proto/IAddon

        (addon-id [_] "hive.carto")

        (addon-type [_] :native)

        (capabilities [_] #{:tools :schema :health-reporting})

        (initialize! [_ config]
          (if (:initialized? @state)
            {:success? true :already-initialized? true}
            (let [port-result
                  (ports/install!
                   (merge (or (:runtime/ports constructor-config) {})
                          (or (:runtime/ports config) {})))]
              (if (r/err? port-result)
                {:success? false
                 :errors [(str "Invalid hive-carto runtime ports: "
                               (pr-str (:explanation port-result)))]}
                (do
                  ;; Carto scan-state KG schema (durable scan-state on KG backend).
                  (carto-scan-state/register-schema!)
                  ;; Carto op-arg malli schemas into the shared hive-spi registry.
                  (op-schemas/install!)
                  ;; Contribute the `carto` subdomain to the consolidated `code` tool.
                  (when (ports/available? :extension/contribute-commands!)
                    (ports/invoke! :extension/contribute-commands!
                                   "code" :hive-carto (build-code-contributions))
                    (log/info "hive-carto: contributed `carto` subdomain to code tool"))
                  (reset! state {:initialized? true})
                  (log/info "hive-carto addon initialized")
                  (run-post-init-hooks! nil)
                  (step-verify-hooks nil)
                  {:success? true
                   :errors []
                   :metadata {:tool-count (count carto-tools/tool-defs)
                              :runtime-ports (ports/status)}})))))

        (shutdown! [_]
          (when (:initialized? @state)
            (op-schemas/uninstall!)
            (when-let [uninstall! (try-resolve
                                   'hive-carto.cartography.catchup-status-addon/uninstall!)]
              (uninstall!))
            (when (ports/available? :extension/retract-contributions!)
              (ports/invoke! :extension/retract-contributions! :hive-carto))
            (reset! state {:initialized? false})
            (ports/clear!))
          nil)

        (tools [_] carto-tools/tool-defs)

        (excluded-tools [_] #{})

        (schema-extensions [_] {"code" code-schema-ext})

        (health [_]
          (let [port-status (ports/status)]
            (cond
              (not (:initialized? @state))
              {:status :down :details {:reason "not initialized"}}

              (:ready? port-status)
              {:status :ok
               :details {:tool-count (count carto-tools/tool-defs)
                         :runtime-ports port-status}}

              :else
              {:status :degraded
               :details {:tool-count (count carto-tools/tool-defs)
                         :runtime-ports port-status}})))

        (hooks [_]
          {:carto/datalog datalog/handle-datalog}))))

(defn addon-ctor
  "Pure manifest constructor: config -> IAddon. The hive-addon mounter or host
   owns registration and lifecycle; hive-carto never self-registers."
  [config]
  (make-addon config))

(def ConstructorConfig
  "Constructor-time config: the manifest's map, whose `:runtime/ports` seeds
   the ports `initialize!` installs. Constructing reads nothing else."
  [:maybe [:map {:closed false} [:runtime/ports {:optional true} [:maybe :map]]]])

(def Addon
  "An IAddon instance. Generates a real constructed addon; constructing one is
   pure (no port is installed until `initialize!`)."
  [:fn {:gen/schema :nil :gen/fmap (fn [_] (make-addon {}))}
   #(satisfies? proto/IAddon %)])

(m/=> addon-ctor [:=> [:cat ConstructorConfig] Addon])

;; =============================================================================
;; L2: Post-init hooks (self-contained; run after init-addon!)
;; =============================================================================

(def ^:private post-init-hooks
  "Carto post-init hooks, run in order after the addon is initialized. Each
   entry is [id fully-qualified-zero-arg-symbol]. Non-halting per hook.
   :carto-admission-revalidate runs first: a mount that follows a hot reload
   finds the admission lanes the previous code built, and migrates them to
   the current lane shape before any hook or command is admitted.
   :carto-structural-provider runs next \u2014 later hooks read source structure
   through the hive-contracts :IStructural seam it installs, and
   :carto-macro-semantics follows it so the declared dependency-macro grammars
   are known to every read path that runs before a scan."
  [[:carto-admission-revalidate 'hive-carto.cartography.admission/revalidate!]
   [:carto-structural-provider 'hive-carto.contracts-provider/register-providers!]
   [:carto-macro-semantics 'hive-carto.cartography.scan.macro-semantics/ensure-defaults!]
   [:carto-preload 'hive-carto.carto-editing.preload/preload!]
   [:catchup-carto-status 'hive-carto.cartography.catchup-status-addon/install!]
   [:carto-editing-events 'hive-carto.carto-editing.events/register-events!]
   [:carto-staleness-projection 'hive-carto.cartography.staleness.watch/install!]
   [:carto-editing-interceptors 'hive-carto.artisan.carto.apply.interceptors/register-interceptors!]
   [:carto-startup-verify 'hive-carto.cartography.handlers.core/verify-carto-startup!]
   [:carto-detector-scheduler 'hive-carto.cartography.detectors.scheduler/start!]
   [:carto-snippet-gc 'hive-carto.cartography.snippet-gc.scheduler/start!]
   [:carto-reconcile-orphan-scans 'hive-carto.cartography.handlers.core/reconcile-orphan-scan-states!]
   [:carto-reconcile-unreprojected-commits 'hive-carto.artisan.action-algebra.commit/reconcile-unreprojected-commits!]
   [:candidate-preview-runtime 'hive-carto.candidate.composition/install-production-runtime!]
   ;; Composition root for the CARTO-VERIFY ladder: a shared serving JVM runs
   ;; the heavy rungs (kondo, typed, generative, ansatz) in worker JVMs, so it
   ;; never loads their checkers ([PERF-SPLIT] 20260807163914-5285d8be).
   [:carto-verify-placement 'hive-carto.cartography.verify.placement/install-from-host!]])

(def ^:private background-hooks
  "Post-init hooks that run off the init thread. Reconciling owed
   re-projections re-scans files and can wait minutes on LSP analysis per
   commit; on the init thread it holds the whole server boot hostage."
  #{:carto-reconcile-unreprojected-commits})

(defn- run-post-init-hooks!
  "Run each carto post-init hook in order. Per-hook try/catch — a failing hook
   logs a warning and does not halt the others. A hook in `background-hooks`
   is required in order but invoked on a future. Returns ctx."
  [ctx]
  (doseq [[id sym] post-init-hooks]
    (try
      (require (symbol (namespace sym)))
      (let [f (resolve sym)]
        (if (background-hooks id)
          (future
            (try (f)
                 (catch Throwable t
                   (log/warn "carto post-init hook" id "failed:" (ex-message t)))))
          (f)))
      (catch Exception e
        (log/warn "carto post-init hook" id "skipped:" (.getMessage e)))))
  ctx)

(defn- step-verify-hooks
  "Warn-only verification that critical carto hooks were applied. Non-halting —
   always returns ctx."
  [ctx]
  (try
    (let [checks
          [(when-let [f (try-resolve 'hive-carto.carto-editing.events/events-registered?)]
             [:carto-editing-events (f)])
           (when-let [f (try-resolve 'hive-carto.artisan.carto.apply.interceptors/interceptors-applied?)]
             [:carto-editing-interceptors (f)])]]
      (doseq [[hook-group applied?] (remove nil? checks)]
        (if (false? applied?)
          (log/warn "carto hook verification:" hook-group "unapplied")
          (log/info "carto hook verification:" hook-group "applied"))))
    (catch Exception e
      (log/debug "carto hook verification failed:" (.getMessage e))))
  ctx)
