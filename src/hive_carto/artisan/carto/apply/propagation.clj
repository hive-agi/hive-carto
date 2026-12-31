;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.apply.propagation
  "Async propagation handlers for carto-editing events:
   :carto/re-scan, :carto/snippet-stale, :carto/edges-dirty and
   :carto/impact-warning. Handlers are non-fatal, async (futures) and
   incremental (per form, never per project).

   Façade and composition root. It owns the seams callers and tests reach by
   qualified name (the vectordb read bridges, `*lsp-data-reader*`,
   `index-file-now!`, `supersede-snippets!`, the `handle-*` / `dispatch-*`
   entry points) and wires the default ports of the namespaces under
   `propagation/`: .common (helpers), .store (write bridges), .lsp-cache,
   .reindex (tier routing + projection lock), .index-file (Clojure arm),
   .foreign (foreign-tier arm), .reconcile (line tags), .snippets, .edges,
   .impact and .dispatch. Every port is passed as a VAR of this ns (or a fn
   reading one at call time), so rebinding a façade fn reaches the pipeline.

   Registration: the four events have ONE registrar,
   hive-carto.carto-editing.events/register-events!, whose bus handlers
   delegate to the handle-* fns here. hive.events is last-writer-wins, so a
   second registration here would silently replace those
."
  (:require [hive-carto.artisan.carto.apply.propagation.common :as common]
            [hive-carto.artisan.carto.apply.propagation.dispatch :as dispatch]
            [hive-carto.artisan.carto.apply.propagation.edges :as edges]
            [hive-carto.artisan.carto.apply.propagation.foreign :as foreign]
            [hive-carto.artisan.carto.apply.propagation.impact :as impact]
            [hive-carto.artisan.carto.apply.propagation.lsp-cache :as lsp-cache]
            [hive-carto.artisan.carto.apply.propagation.reconcile :as reconcile]
            [hive-carto.artisan.carto.apply.propagation.reindex :as reindex]
            [hive-carto.artisan.carto.apply.propagation.snippets :as snippets]
            [hive-carto.artisan.carto.apply.propagation.store :as store]
            [hive-carto.carto-editing.reprojection-owed :as owed]
            [hive-dsl.result :refer [rescue rescue-log]]
            [hive-spi.log.ports :as log]
            [hive-weave.pool :as wpool]
            [malli.core :as m]
            [hive-carto.carto-editing.reindex-pending :as pending]))

;; =============================================================================
;; Vectordb read bridges (the golden tests' seams)
;; =============================================================================

(defn query-carto-entries
  "Query carto memory entries by tags via the vectordb facade (Milvus backend).
   Returns vector of entry maps or []."
  [tags project-id & {:keys [limit] :or {limit 10}}]
  (if-let [query-fn (common/resolve-fn 'hive-carto.cartography.vectordb-facade/query-entries)]
    (rescue-log "query-carto-entries"
  []
  (or (seq (query-fn {:tags       (vec tags)
                            :limit      limit
                            :project-id project-id}))
            []))
    []))

(defn get-entry-by-id
  "Retrieve a memory entry by ID. Returns entry map or nil."
  [entry-id]
  (when-let [get-fn (common/resolve-fn 'hive-carto.cartography.vectordb-facade/get-entry-by-id)]
    (rescue nil
  (get-fn entry-id))))

(defn- resolve-entry-id-for-qname
  "Look up the carto snippet entry ID for a qualified name. Returns ID or nil.
   Routes through this ns's `query-carto-entries` var, the golden tests' seam."
  [qualified-name project-id]
  (:id (first (query-carto-entries ["carto" (str "qn:" qualified-name)]
                                   project-id :limit 1))))

(defn- file-row-count
  "How many carto rows the store holds tagged `file:<file-path>` in
   `project-id`: what a following qn operation can now resolve."
  [file-path project-id]
  (count (query-carto-entries ["carto" (str "file:" file-path)] project-id
                              :limit 10000)))

;; =============================================================================
;; Cached LSP analysis (stale-ok; never triggers a run)
;; =============================================================================

(defn read-cached-analysis
  "Project the sidecar's cached analysis for `pid` to {:var-defs :call-graph},
   or nil. See `propagation.lsp-cache/read-cached-analysis`."
  [collaborators pid]
  (lsp-cache/read-cached-analysis collaborators pid))

(defn cached-lsp-data
  "The LAST project analysis the LSP sidecar wrote for `pid`, read stale-ok,
   or nil. NEVER triggers an analysis. See `propagation.lsp-cache`."
  [pid]
  (lsp-cache/cached-lsp-data pid))

(def ^:dynamic *lsp-data-reader*
  "Seam: (fn [pid] -> {:var-defs :call-graph} | nil) the propagation handlers
   read project analysis through. Must never trigger an analysis run; the
   default reads the sidecar cache stale-ok (`cached-lsp-data`)."
  #'cached-lsp-data)

(defn- read-lsp-data
  "Read through `*lsp-data-reader*` as bound at CALL time."
  [pid]
  (*lsp-data-reader* pid))

;; =============================================================================
;; Handler 1: :carto/re-scan — single-file re-index
;; =============================================================================

(defn- foreign-index-file-now!
  "The foreign-tier arm (`propagation.foreign/index-file!`), counting the
   file's rows through this ns's store seam unless `count-fn` is given."
  [{:keys [count-fn] :as args}]
  (foreign/index-file! (assoc args :count-fn (or count-fn #'file-row-count))))

(defn- reconcile-line-tags!
  "See `propagation.reconcile/reconcile-line-tags!`."
  [args]
  (reconcile/reconcile-line-tags! args))

(defn- clojure-index-ports
  "The default ports of `index-file/index-clojure-file!`. The prior rows of
   the file are read through this ns's `query-carto-entries` (the golden
   tests' seam) in ONE query on the file's `file:` tag; the facade matches
   both the relative and the absolute spelling of the path."
  []
  {:outline        common/get-outline
   :prior-rows     (fn [file-path project-id]
                     (query-carto-entries ["carto" (str "file:" file-path)]
                                          project-id :limit 10000))
   :index-entries! (or (common/resolve-fn
                        'hive-carto.cartography.vectordb-facade/index-memory-entries!)
                       (fn [entries] (vec (repeat (count entries) nil))))
   :add-edges!     store/add-carto-edges!
   :content-hash   (common/resolve-fn 'hive-carto.cartography.vectordb-facade/content-hash)
   :scope-tags     common/inject-scope-tags
   :reconcile      reconcile-line-tags!
   :derive-ns      common/derive-ns-from-file-path
   :rows-by-ids    (common/resolve-fn 'hive-carto.cartography.vectordb-facade/get-entries-by-ids)
   :move-rows!     (some-> (common/resolve-fn
                            'hive-carto.cartography.scan.adapters/resolve-position-writer)
                           (apply []))})

(defn index-file-now!
  "Synchronously index one file and supersede old carto snippets: the
   single-file indexing primitive of create-file, a rolled-back
   transaction's restore re-index, :carto/re-scan and the raw-splice
   post-write pass. Receives {:file path :stale-forms [names]? :scope ...};
   answers the status map {:ok? :mode :file :scope :forms-indexed
   :forms-attempted :error?} (`propagation.reindex` documents the tier arms).

   Runs holding FILE's projection lock (`projection-lock`) from its outline
   read to its last snippet write, so its rows are ordered against every
   other re-projection of the file. The lock is reentrant: the post-write
   pass, which already holds it, re-enters. A lock timeout never throws; it
   answers :ok? false with the reason, as any other index failure does."
  [event]
  (reindex/index-file-locked! event {:foreign-index! #'foreign-index-file-now!
                                     :clojure-ports  #'clojure-index-ports}))

(defn handle-re-scan
  "Asynchronously re-scan stale forms in one file. Fire-and-forget; callers
   that need indexing completed before their next operation call
   `index-file-now!`."
  [event]
  (wpool/bound-future
    (index-file-now! event)))

;; =============================================================================
;; Handler 1b: :carto/snippet-stale
;; =============================================================================

(defn supersede-snippets!
  "Update snippets for changed forms and purge explicitly deleted occurrences
   ({:qn :deleted-lines}, the pre-write start line selecting one duplicate),
   then reconcile every OTHER row's `line:` tag. Returns
   {:file :forms :line-reconcile}. The handler the `:file/write` path reaches.

   Runs holding FILE's projection lock (`projection-lock`) from its outline
   read to its last snippet write, after the write and outside the file lock
   (lock order write lock -> projection lock). Throws
   :carto/projection-locked when the lock is not acquired in time."
  [event]
  (snippets/supersede! event {:query-entries #'query-carto-entries
                              :reconcile     #'reconcile-line-tags!}))

(defn owe-on-failure!
  "Run F, the re-projection LABEL performs for FILE under SCOPE, and answer
   its value. A re-projection that throws (its projection lock timed out, a
   store failed) is logged and leaves FILE owed in `reprojection-owed`
   instead of only logged: a write-form, insert-form or delete-form creates
   no commit, so nothing else would remember that its KG re-projection never
   happened. Answers nil then. reconcile re-projects owed files."
  [label file scope f]
  (try
    (f)
    (catch Throwable t
      (let [why (str label " failed: " (or (ex-message t) t))]
        (log/warn "Carto" why "; re-projection of" file "stays owed")
        (owed/mark! file scope why)
        nil))))

(defn handle-snippet-stale
  "Future-wrapped handler for :carto/snippet-stale events. Fire-and-forget:
   a failure never reaches the caller, and leaves the file's re-projection
   owed (`owe-on-failure!`). The file is `reindex-pending` from dispatch until
   the pass ends, so a plan verb that misses its forms in the KG meanwhile can
   say why and read them from disk."
  [event-data]
  (let [file    (:file event-data)
        started (pending/mark! file (:project-id event-data))]
    (wpool/bound-future
      (try
        (owe-on-failure! "carto-snippet-stale" file (:project-id event-data)
                         #(supersede-snippets! event-data))
        (finally (pending/settle! file started))))))

;; =============================================================================
;; Handler 2: :carto/edges-dirty
;; =============================================================================

(defn- refresh-implements-edges!
  "See `propagation.edges/refresh-implements-edges!`; protocol qns resolve
   through this ns's `resolve-entry-id-for-qname`."
  [entry-id file-ns fn-name pid impls]
  (edges/refresh-implements-edges! #'resolve-entry-id-for-qname
                                   entry-id file-ns fn-name pid impls))

(defn handle-edges-dirty
  "Re-analyze the changed forms' callees and update KG edges.

   Receives: {:file path, :changed-fns [\"fn-a\"], :scope str} - :project-id
   accepted as a :scope synonym. Runs a FRESH single-file clj-kondo analysis
   (the project LSP cache is stale right after a write), then per changed fn
   rewrites its outgoing :depends-on edges and refreshes :implements from the
   CACHED project analysis, read once per write and never dumped
   (`propagation.edges`).

   Runs holding FILE's projection lock, as `supersede-snippets!` does.
   Non-blocking, best-effort: a failure never reaches the caller and leaves
   the file's re-projection owed (`owe-on-failure!`)."
  [{:keys [file scope project-id] :as event}]
  (wpool/bound-future
    (owe-on-failure!
     "carto-edges-dirty" file (or scope project-id)
     (fn []
       (edges/refresh-edges! event {:resolve-entry-id    #'resolve-entry-id-for-qname
                                    :refresh-implements! #'refresh-implements-edges!
                                    :lsp-data            read-lsp-data})))))

;; =============================================================================
;; Handler 3: :carto/impact-warning
;; =============================================================================

(defn find-callers-via-kg
  "Find callers of a function by traversing incoming :depends-on edges in the
   :carto SLOT. Returns [{:id str :name str :ns str}] or []."
  [entry-id project-id]
  (impact/find-callers-via-kg #'get-entry-by-id entry-id project-id))

(defn find-callers-via-lsp
  "Find callers of a function via the CACHED LSP call graph (stale-ok; never
   triggers an analysis run). Returns [{:ns :fn :file :line}] or []."
  [fn-ns fn-name project-id]
  (impact/find-callers-via-lsp read-lsp-data fn-ns fn-name project-id))

(defn inject-piggyback-warning!
  "Deliver a warning message via dual-path piggyback (local instruction push
   + hivemind shout). Best-effort."
  [message]
  (impact/inject-piggyback-warning! message))

(defn handle-impact-warning
  "Notify callers of changed function signatures via piggyback.

   Receives: {:file path, :changed-fns [\"fn-a\" \"fn-b\"], :scope str}. Per
   changed fn: KG callers, LSP-cache callers when the KG has none, then a
   ⚠ warning delivered by `inject-piggyback-warning!`.
   Non-blocking, best-effort. If piggyback fails, log and continue."
  [event]
  (wpool/bound-future
    (impact/warn! event {:resolve-entry-id #'resolve-entry-id-for-qname
                         :callers-via-kg   #'find-callers-via-kg
                         :callers-via-lsp  #'find-callers-via-lsp
                         :inject!          #'inject-piggyback-warning!})))

;; =============================================================================
;; Direct Dispatch (for use outside the event system)
;; =============================================================================

(defn dispatch-re-scan!
  "Dispatch a :carto/re-scan event, or call the handler directly if events
   unavailable. Accepts :file or :path and carries BOTH on the event (the bus
   handler keys on :path, handle-re-scan on :file).
   Rationale (the key mismatch this bridges): an earlier design decision."
  [event-data]
  (let [file (or (:file event-data) (:path event-data))]
    (dispatch/dispatch! :carto/re-scan #'handle-re-scan
                        (assoc event-data :file file :path file))))

(defn dispatch-snippet-stale!
  "Dispatch a :carto/snippet-stale event, or call the handler directly if events unavailable."
  [event-data]
  (dispatch/dispatch! :carto/snippet-stale #'handle-snippet-stale event-data))

(defn dispatch-edges-dirty!
  "Dispatch a :carto/edges-dirty event, or call the handler directly if events unavailable."
  [event-data]
  (dispatch/dispatch! :carto/edges-dirty #'handle-edges-dirty event-data))

(defn dispatch-impact-warning!
  "Dispatch a :carto/impact-warning event, or call the handler directly if events unavailable."
  [event-data]
  (dispatch/dispatch! :carto/impact-warning #'handle-impact-warning event-data))

(def ^:private Future
  "What a fire-and-forget handler returns."
  [:fn {:gen/return (delay nil)} future?])

(def ^:private Event
  [:map [:file {:optional true} :any] [:path {:optional true} :any]])

(def ^:private Entry
  [:map [:id {:optional true} :any] [:tags {:optional true} [:maybe [:sequential :any]]]])

(def ^:private QueryOpts
  [:* [:cat [:= :limit] :int]])

(m/=> query-carto-entries [:=> [:cat [:sequential :any] :any QueryOpts] [:vector Entry]])

(m/=> get-entry-by-id [:=> [:cat :any] [:maybe Entry]])

(m/=> read-cached-analysis [:=> [:cat lsp-cache/Collaborators :any] [:maybe lsp-cache/LspData]])

(m/=> cached-lsp-data [:=> [:cat :any] [:maybe lsp-cache/LspData]])

(m/=> index-file-now! [:=> [:cat reindex/ReindexEvent] reindex/ReindexStatus])

(m/=> handle-re-scan [:=> [:cat Event] Future])

(m/=> supersede-snippets! [:=> [:cat Event] [:map [:file :string] [:forms [:int {:min 0}]]]])

(m/=> owe-on-failure! [:=> [:cat :string :any :any [:fn {:gen/return (constantly :done)} ifn?]] :any])

(m/=> handle-snippet-stale [:=> [:cat Event] Future])

(m/=> handle-edges-dirty [:=> [:cat Event] Future])

(m/=> find-callers-via-kg [:=> [:cat :any :any] [:vector impact/KgCaller]])

(m/=> find-callers-via-lsp [:=> [:cat :any :any :any] [:vector common/CallSite]])

(m/=> inject-piggyback-warning! [:=> [:cat :string] :any])

(m/=> handle-impact-warning [:=> [:cat Event] Future])

(m/=> dispatch-re-scan! [:=> [:cat Event] :any])

(m/=> dispatch-snippet-stale! [:=> [:cat Event] :any])

(m/=> dispatch-edges-dirty! [:=> [:cat Event] :any])

(m/=> dispatch-impact-warning! [:=> [:cat Event] :any])
