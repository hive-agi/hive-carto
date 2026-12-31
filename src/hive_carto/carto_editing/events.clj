;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.events
  "Event definitions and registration for transparent carto-driven file operations.

   Defines six event types that form the foundation of the carto-editing
   interceptor pipeline:

   Synchronous (interceptor-bearing):
   - :file/read          — emitted around every file read operation
   - :file/write         — emitted around every file write operation

   Asynchronous (fire-and-forget propagation):
   - :carto/re-scan      — re-scan stale forms after read detects staleness
   - :carto/snippet-stale — supersede stale carto snippets after write
   - :carto/edges-dirty  — re-analyze call graph after signature change
   - :carto/impact-warning — traverse callers, deliver piggyback warning

   The :file/read and :file/write events are registered with empty interceptor
   chains so that other modules (interceptors.clj, propagation.clj) can attach
   :before/:after interceptors via append-interceptor! without modifying this
   file (OCP).

   Async events use fire-and-forget dispatch via futures — handlers run
   background work and never block the caller.

   Registration soft-resolves hive.events,
   maintaining zero compile-time coupling to hive-mcp (addon pattern)."
  (:require [hive-spi.log.ports :as log]
[hive-dsl.result :as result :refer [rescue]]
[hive-weave.safe :as safe]
            [hive-carto.carto-editing.file-guard :as fg]))

;; =============================================================================
;; Resolution Helpers
;; =============================================================================

(defn- try-resolve-sym
  "Resolve a qualified symbol via requiring-resolve. Returns var or nil."
  [sym]
  (rescue nil
    (requiring-resolve sym)))

;; =============================================================================
;; Event Handlers — Synchronous (:file/read, :file/write)
;; =============================================================================
;;
;; These handlers are intentionally minimal. The real intelligence lives in
;; interceptors attached by other modules via append-interceptor!.
;; The handler just produces a :mcp-response effect from the coeffects
;; populated by the interceptor chain.

(defn handle-file-read
  "Handler for :file/read events.

   Expects event data (second element of event vector):
     {:path       \"/absolute/path/to/file.clj\"
      :offset     0        ; optional, line offset
      :limit      2000     ; optional, max lines
      :requester  :smart-read | :read-file | :analysis}

   The handler produces effects from whatever the interceptor chain
   has assembled in coeffects. Interceptors may inject:
   - :carto-snippets  — cached form-level data from KG
   - :carto-stale?    — staleness flag triggering re-scan
   - :kg-context      — callers, callees, edges from KG
   - :file-content    — the raw file content (fallback/always)

   Returns effects map (consumed by do-fx)."
  [coeffects [_ {:keys [path] :as params}]]
  (let [carto-stale?  (get coeffects :carto-stale? false)
        carto-snippets (get coeffects :carto-snippets)
        kg-context     (get coeffects :kg-context)]
    (cond-> {:mcp-response {:path path
                            :params params}
             :log {:level :debug
                   :message (str "file/read: " path
                                 (when carto-stale? " [stale]"))}}
      ;; When stale, dispatch async re-scan (fire-and-forget)
      carto-stale?
      (assoc :dispatch-later
             {:ms 0
              :dispatch [:carto/re-scan {:path path
                                         :source :file-read}]})
      ;; Attach carto data when available
      carto-snippets
      (assoc-in [:mcp-response :carto-snippets] carto-snippets)
      kg-context
      (assoc-in [:mcp-response :kg-context] kg-context))))

(defn- perform-write!
  "Actually write :content to disk. The target is the :path param; the
   :carto-resolved file (set by the carto-resolve interceptor when :fn-name
   routed the write via KG) is used only when no :path was given. A caller
   that passes :path has already resolved and bounded its target under its
   own scope, and the interceptor's re-resolution reads the index, which can
   answer another checkout of the same project. Returns the target path on
   success, {:conflict map} when the write was refused, nil on failure.

   Short-circuits when :carto-conflict? is set in coeffects (i.e. the
   carto-resolve :before interceptor detected an :expected-hash mismatch
   against the current disk hash). In that case NO write occurs — the
   conflict payload is surfaced back through the handler's :mcp-response.

   The write itself runs holding the target's carto file lock
   (`file-guard/with-file-locks`). Under that lock :expected-hash, when
   given, is compared with the disk again; a mismatch refuses the write as
   :carto/write-conflict, and a lock that cannot be acquired in time
   refuses it as :carto/file-locked. Both come back as {:conflict map}.

   Prefers a registered :write-file fx handler so behavior is overridable
   (e.g. tests can stub writes); falls back to `file-guard/atomic-write!`
   when no handler has been registered yet."
  [coeffects params]
  (if (:carto-conflict? coeffects)
    (do (log/debug "file/write: short-circuited by :carto-conflict?") nil)
    (try
      (let [target   (or (:path params)
                         (get-in coeffects [:carto-resolved :file]))
            content  (:content params)
            expected (fg/normalize-hash (:expected-hash params))]
        (when (and target content)
          (fg/with-file-locks [target]
            (let [actual (when expected (fg/file-hash target))]
              (if (and expected (not= expected actual))
                {:conflict {:error         :carto/write-conflict
                            :file          target
                            :expected-hash expected
                            :actual-hash   actual
                            :message       (str "carto write refused: " target
                                                " changed since the edit was planned."
                                                " Re-read it and plan again.")}}
                (do
                  (if-let [fx (some-> (try-resolve-sym 'hive.events/get-fx)
                                      (#(% :write-file)))]
                    (fx {:path target :content content})
                    (fg/atomic-write! target content))
                  target))))))
      (catch clojure.lang.ExceptionInfo e
        (if (fg/locked-error? e)
          {:conflict (assoc (ex-data e) :message (ex-message e))}
          (do (log/warn "file/write: write failed for" (:path params) ":" (ex-message e))
              nil)))
      (catch Exception e
        (log/warn "file/write: spit failed for" (:path params) ":" (.getMessage e))
        nil))))

(declare handle-file-write-ok)

(defn handle-file-write
  "Handler for :file/write events.

   Expects event data:
     {:path       \"/absolute/path/to/file.clj\"
      :content    \"(ns foo.bar)...\"    ; new file content
      :old-content \"(ns foo.bar)...\"   ; previous content (when available)
      :fn-name    \"my-fn\"              ; optional, for surgical edits
      :requester  :file-write | :analysis}

   Coeffects the carto-resolve :before interceptor may inject:
   - :carto-resolved    — {:file ...} resolved from :fn-name via the KG
   - :carto-old-content / :carto-old-hash / :carto-old-outline — the
     pre-write snapshot carto-propagate :after diffs against
   - :carto-conflict? / :carto-conflict — opt-in :expected-hash mismatch

   Side effect — the handler performs the actual spit to disk before
   returning its effects map. The write must happen *inside the handler
   function* (not as a deferred re-frame fx) because dispatch runs do-fx
   only AFTER every :after interceptor has finished; a deferred write
   would let carto-propagate re-read stale disk content and miss the
   change. Running the write in the handler body places it between
   carto-resolve :before (which snapshots old content/hash/outline) and
   carto-propagate :after (which diffs new disk content).

   Propagation events are NOT this handler's. carto-propagate :after builds
   :carto/snippet-stale, :carto/edges-dirty and :carto/impact-warning into
   :dispatch-n (write-diff/build-propagation-events). :carto/re-scan is
   never emitted from a write: it serves stale reads (carto-enrich :after),
   dispatch-re-scan! (create-file) and manual dispatch."
  [coeffects [_ {:keys [path] :as params}]]
  (if (:carto-conflict? coeffects)
    ;; Opt-in write conflict detection fired: do NOT write, surface the
    ;; conflict payload as the :mcp-response + :carto-conflict effect.
    (let [conflict (:carto-conflict coeffects)]
      {:mcp-response  conflict
       :carto-conflict conflict
       :log {:level :warn
             :message (str "file/write: write-conflict on " path
                           " (expected " (:expected-hash conflict)
                           " actual "    (:actual-hash conflict) ")")}})
    (handle-file-write-ok coeffects path params)))

(defn- handle-file-write-ok
  "Happy-path body of handle-file-write. Performs the write synchronously
   (carto-propagate :after must see the new file on disk) and answers the
   MCP response. A write `perform-write!` refused is answered like the
   interceptor's conflict: :mcp-response and :carto-conflict carry it.

   Emits no propagation events of its own. The write path's
   :carto/snippet-stale, :carto/edges-dirty and :carto/impact-warning are the
   carto-propagate interceptor's :dispatch-n effect, built by
   write-diff/build-propagation-events from the on-disk diff. :carto/re-scan
   is never emitted from a write."
  [coeffects path params]
  (let [written (perform-write! coeffects params)]
    (if-let [conflict (:conflict written)]
      {:mcp-response   conflict
       :carto-conflict conflict
       :log {:level   :warn
             :message (str "file/write: refused on " path " " (:error conflict))}}
      {:mcp-response {:path   path
                      :params params}
       :log {:level   :debug
             :message (str "file/write: " path)}})))

;; =============================================================================
;; Event Handlers — Asynchronous (fire-and-forget)
;; =============================================================================
;;
;; These handlers run background work. Implementations are stubs here —
;; real logic lives in propagation.clj and is wired via interceptors
;; or requiring-resolve at handler invocation time.

(defn handle-carto-re-scan
  "Handler for :carto/re-scan events (async).

   Re-scans changed/stale forms in the given file, not the entire project.
   Supersedes old carto snippets with freshly extracted ones, and on an
   incremental pass reconciles the `line:` tags of the file's other rows.
   Leaves the file's content-hash alone: `carto sync` owns that slot.

   Event data:
     {:path        \"/path/to/file.clj\"
      :stale-forms [\"fn-a\" \"fn-b\"]  ; optional — full-file when absent
      :scope       \"project-id\"      ; optional — defaults inside handler
      :source      :file-read | :file-write | :manual}"
  [_coeffects [_ {:keys [path stale-forms scope source]}]]
  (safe/safe-future {:timeout-ms 30000 :name "carto/re-scan"}
    (result/rescue-log "carto/re-scan" nil
      (when-let [re-scan! (try-resolve-sym
                           'hive-carto.artisan.carto.apply.propagation/handle-re-scan)]
        (re-scan! {:file        path
                   :stale-forms stale-forms
                   :scope       scope})
        (log/debug "carto/re-scan completed:" path "source:" source))))
  {:log {:level :debug
         :message (str "carto/re-scan dispatched for " path)}})

(defn handle-carto-snippet-stale
  "Handler for :carto/snippet-stale events (async).

   Supersedes stale carto snippets for specific qualified forms that
   changed after a file write. Delegates to
   hive-carto.artisan.carto.apply.propagation/handle-snippet-stale which
   wraps the work in a safe-future for fire-and-forget delivery.

   Event data (emitted by carto-editing interceptors build-propagation-events):
     {:file          \"/path/to/file.clj\"
      :changed-forms [\"some.ns/fn-a\" \"some.ns/fn-b\"]
      :project-id    \"hive-mcp\"}"
  [_coeffects [_ event-data]]
  (let [{:keys [file changed-forms]} event-data]
    (safe/safe-future {:timeout-ms 15000 :name "carto/snippet-stale"}
      (result/rescue-log "carto/snippet-stale" nil
        (if-let [handle! (try-resolve-sym
                          'hive-carto.artisan.carto.apply.propagation/handle-snippet-stale)]
          (handle! event-data)
          (log/debug "carto/snippet-stale: propagation handler unresolved for" file))))
    {:log {:level :debug
           :message (str "carto/snippet-stale dispatched: "
                         (count changed-forms) " forms in " file)}}))

(defn handle-carto-edges-dirty
  "Handler for :carto/edges-dirty events (async).

   Delegates to propagation/handle-edges-dirty: retracts the changed forms'
   outgoing :depends-on edges and re-creates them from the current call
   graph; refreshes :implements on protocol changes. (Previously resolved a
   nonexistent propagation/refresh-edges! against a mismatched payload shape
   - a silent double no-op, an earlier bug report.)

   Event data: {:file str :changed-fns [name ...] :old-sigs {} :new-sigs {}
                :scope str :project-id str}"
  [_coeffects [_ {:keys [file changed-fns] :as data}]]
  (safe/safe-future {:timeout-ms 30000 :name "carto/edges-dirty"}
    (result/rescue-log "carto/edges-dirty" nil
      (when-let [reconcile! (try-resolve-sym
                             'hive-carto.artisan.carto.apply.propagation/handle-edges-dirty)]
        (reconcile! data)
        (log/debug "carto/edges-dirty: reconciling edges for"
                   (count changed-fns) "form(s) in" file))))
  {:log {:level :debug
         :message (str "carto/edges-dirty dispatched: "
                       (count changed-fns) " form(s) in " file)}})

(defn handle-carto-impact-warning
  "Handler for :carto/impact-warning events (async).

   Delegates to propagation/handle-impact-warning, which finds the callers of
   each changed function (KG :depends-on, LSP fallback) and delivers a warning
   via piggyback. This namespace is the single registrar of the event
; it previously resolved a nonexistent
   propagation/emit-impact-warning! against a {:path :signatures} payload, a
   silent no-op.

   Event data (write-diff/build-propagation-events):
     {:file \"/path/to/file.clj\" :changed-fns [\"fn-a\"] :caller-count n
      :project-id \"proj\"}  ; :scope, when present, wins over :project-id"
  [_coeffects [_ {:keys [file changed-fns scope project-id] :as data}]]
  (safe/safe-future {:timeout-ms 15000 :name "carto/impact-warning"}
    (result/rescue-log "carto/impact-warning" nil
      (when-let [warn! (try-resolve-sym
                        'hive-carto.artisan.carto.apply.propagation/handle-impact-warning)]
        (warn! (assoc data :scope (or scope project-id)))
        (log/debug "carto/impact-warning: warning callers of"
                   (count changed-fns) "form(s) in" file))))
  {:log {:level :debug
         :message (str "carto/impact-warning dispatched: "
                       (count changed-fns) " form(s) in " file)}})

(defn handle-carto-mutation
  "Handler for Carto mutation lifecycle events."
  [_coeffects [_ _event-data]]
  {})

;; =============================================================================
;; Async Dispatch Effect Handler
;; =============================================================================
;;
;; Registers a :dispatch-later effect that dispatches events asynchronously.
;; Similar to re-frame's dispatch-later but simpler — just fires on a future.

(defn- register-dispatch-later-fx!
  "Register the :dispatch-later effect handler for delayed async dispatch.
   Takes {:ms N :dispatch [:event-id data]} and dispatches after N ms
   (on a future, so the caller is never blocked).

   Note: for fire-and-forget dispatch of multiple events from one handler,
   prefer the built-in :dispatch-n effect (vector of event vectors).
   :dispatch-later is only needed when an actual delay is required.

   Idempotent — safe to call multiple times."
  []
  (when-let [reg-fx (try-resolve-sym 'hive.events/reg-fx)]
    (when-let [dispatch (try-resolve-sym 'hive.events/dispatch-sync)]
      (reg-fx :dispatch-later
              (fn [{:keys [ms dispatch-event] :as data}]
                (let [event (or dispatch-event (:dispatch data))]
                  (if (and ms (pos? ms))
                    (future
                      (Thread/sleep ms)
                      (try (dispatch event)
                           (catch Exception e
                             (log/debug "dispatch-later failed:" (.getMessage e)))))
                    (future
                      (try (dispatch event)
                           (catch Exception e
                             (log/debug "dispatch-later failed:" (.getMessage e))))))))))))

(defn- register-write-file-fx!
  "Register the :write-file effect handler. Takes {:path str :content str}
   and replaces the file atomically (`file-guard/atomic-write!`).

   Note: :write-file is NOT consumed via the usual do-fx path for the
   :file/write event, because do-fx only runs after all :after interceptors
   and would be too late for carto-propagate to observe the change. Instead
   the :file/write handler looks up this fx via get-fx-handler and invokes
   it synchronously. Registering it as a reg-fx still gives tests a single
   extension point to stub (via unreg-fx + reg-fx) and makes the effect
   reusable from other handlers that want a plain write.

   Idempotent — safe to call multiple times."
  []
  (when-let [reg-fx (try-resolve-sym 'hive.events/reg-fx)]
    (reg-fx :write-file
            (fn [{:keys [path content]}]
              (when (and path content)
                (fg/atomic-write! path content))))))

;; =============================================================================
;; Event Registration
;; =============================================================================

(defn register-events!
  "Register all carto-editing event types with hive-mcp event system.

   Synchronous events (:file/read, :file/write) are registered with empty
   interceptor chains -- other modules attach interceptors via append-interceptor!.

   Async events (:carto/*) are registered with minimal chains and fire-and-forget
   handlers that delegate to propagation.clj via requiring-resolve.

   Also registers :dispatch-later effect handler for async event chaining.

   Called from hive-knowledge.init as a post-init hook.
   Idempotent -- safe to call multiple times."
  []
  (when-let [reg-event (try-resolve-sym 'hive.events/reg-event-fx)]
    (register-dispatch-later-fx!)
    (register-write-file-fx!)

    (reg-event :file/read
               []
               handle-file-read)

    (reg-event :file/write
               []
               handle-file-write)

    (reg-event :carto/re-scan
               []
               handle-carto-re-scan)

    (reg-event :carto/snippet-stale
               []
               handle-carto-snippet-stale)

    (reg-event :carto/edges-dirty
               []
               handle-carto-edges-dirty)

    (reg-event :carto/impact-warning
               []
               handle-carto-impact-warning)

    (reg-event :carto/mutation
               []
               handle-carto-mutation)

    (log/info "carto-editing events registered: :file/read :file/write :carto/re-scan :carto/snippet-stale :carto/edges-dirty :carto/impact-warning :carto/mutation")))

;; =============================================================================
;; Verification
;; =============================================================================

(defn events-registered?
  "Check which carto-editing events are registered."
  []
  (if-let [handler-registered? (try-resolve-sym 'hive.events/event-registered?)]
    {:file/read            (boolean (handler-registered? :file/read))
     :file/write           (boolean (handler-registered? :file/write))
     :carto/re-scan        (boolean (handler-registered? :carto/re-scan))
     :carto/snippet-stale  (boolean (handler-registered? :carto/snippet-stale))
     :carto/edges-dirty    (boolean (handler-registered? :carto/edges-dirty))
     :carto/impact-warning (boolean (handler-registered? :carto/impact-warning))
     :carto/mutation       (boolean (handler-registered? :carto/mutation))}
    {:error "event system not available"}))