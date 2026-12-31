;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan
  "Scan pipeline for codebase cartography.

   Extracts form-level data from LSP + structural analysis,
   persists as snippet memories with KG edges.

   Flow: LSP data -> structural outlines -> snippet memories + KG edges + content hashes

   Uses requiring-resolve for all hive-mcp bridges (no compile-time coupling)."
  (:require [hive-contracts.registry :as contracts]
            [hive-carto.cartography.config :as carto-config]
            [clojure.string :as str]
            [hive-dsl.result :as r]
            [hive-spi.log.ports :as log]
            [hive-carto.cartography.parser-pool.pool :as pool]
            [hive-carto.cartography.parser-pool.lifecycle :as pool-lifecycle]
            [clojure.core.async :as async]
            [hive-carto.cartography.scan.analysis :as analysis]
            [hive-carto.cartography.scan.digest :as digest]
            [hive-carto.cartography.scan.tags :as tags]
            [hive-carto.cartography.scan.paths :as paths]
            [hive-carto.cartography.scan.diagnostics :as diagnostics]
            [hive-carto.cartography.scan.snippet-index :as snippet-index]
            [hive-carto.cartography.scan.edge :as edge]
            [hive-carto.cartography.scan.dedupe :as dedupe]
            [hive-carto.cartography.scan.edge-writer :as edge-writer]
            [hive-carto.cartography.scan.hashes :as hashes]
            [hive-carto.cartography.scan.loop :as scan-loop]
            [hive-carto.cartography.scan.collect :as collect]
            [hive-carto.cartography.scan.adapters :as adapters]
            [hive-carto.cartography.scan.ports :as ports]
            [hive-carto.cartography.scan.remap :as remap]
            [hive-carto.cartography.scan.sentinel-pin :as sentinel-pin]
            [hive-carto.cartography.scan.discovery :as discovery]
            [hive-carto.cartography.scan.collectors :as collectors]
            [hive-carto.cartography.scan.result :as result]
            [hive-carto.cartography.scope :as carto-scope]
            [hive-carto.cartography.scan.edge-policy :as edge-policy]
            [hive-carto.cartography.search-paths :as search-paths]
            [hive-carto.carto-editing.kondo-cache :as kondo-cache]
            [hive-carto.cartography.scan.dependency-semantics :as dependency-semantics]
            [hive-carto.cartography.reconcile :as reconcile]
            [hive-carto.cartography.reconcile.edges :as reconcile-edges]
            [hive-shape.fs.source-exts :as ext]
            [hive-carto.cartography.scan.macro-semantics :as macro-semantics]
            [hive-carto.cartography.staleness.stat-cache :as stat-cache]
            [hive-carto.cartography.scan.kondo-union :as kondo-union]
            [hive-carto.cartography.ns-context :as ns-context]
            [hive-carto.cartography.scan.reap :as reap]
            [hive-carto.cartography.scan.parallel :as parallel]
            [hive-carto.cartography.scan.outline-cache :as outline-cache]
            [hive-carto.cartography.scan.heap-pressure :as heap-pressure]
            [hive-carto.cartography.scan.incremental-analysis :as incremental-analysis]
            [hive-carto.cartography.scan.worktree :as worktree]
            [hive-carto.carto-editing.kg-stage :as kg-stage]
            [hive-carto.cartography.scan.snippet-fanout :as snippet-fanout]
            [hive-carto.cartography.scope-roots :as scope-roots]
            [hive-carto.cartography.scan.scope-prep :as scope-prep]
            [hive-carto.cartography.scan.cutoff :as scan-cutoff])
  (:import))

(def ^:dynamic *scan-entry-indexer*
  "The `ports/IEntryIndexer` a scan batch-embeds and upserts its snippet
   entries through. nil, the default, resolves the production vectordb
   adapter at call time (`adapters/resolve-entry-indexer`). Bind it around
   ONE scan to observe or redirect what that scan indexes: the end-to-end
   scan tests bind a recording indexer here. Never bind it globally."
  nil)

(def ^:dynamic *scan-find-existing*
  "The `(fn [id] -> existing-entry | nil)` the dedupe core asks whether a
   snippet row already exists at a canonical id (hit vs miss, and for a miss,
   updated vs inserted). nil, the default, resolves the production vectordb
   lookup (`adapters/resolve-find-existing-fn`). Bind it with
   `*scan-entry-indexer*` so a recorded index answers its own lookups."
  nil)

(def ^:dynamic *scan-position-writer*
  "The `(fn [[{:id :project-id :tags}]] -> [result-or-nil])` a scan writes
   the position of a moved form through: a row whose content-hash is
   unchanged and whose tags differ only in `line:`. Positional; a nil result
   sends that form through the full index write. nil, the default, resolves
   the production metadata write (`adapters/resolve-position-writer`) unless
   a recorded index is bound, which then moves nothing."
  nil)

(declare batch-add-memory-entries-core*)

(declare collect-call-edges)

(declare silent-failure-error silent-edges-warning merge-parser-reply merge-collected-file)

(declare file-uri->path)

(declare edge-phase-done-phase)

;; =============================================================================
;; Symbol Resolution (lazy — no compile-time coupling)
;; Relocated to scan.adapters (L6 composition root) @ step 13; the re-export
;; shim keeps the private FQN bound by the facade's requiring-resolve bridges.
;; scan-edges-trifecta's redef seam now targets adapters/resolve-fn directly.
;; =============================================================================

(defn sync-source-paths!
  "Run pre-scan source-path sync for `project-id`. Public so handle-sync can
   heal a stale sidecar dump before its no-changes short-circuit
   (kanban 20260629195812). Returns the adapter result map — `:changed?
   true` means a fresh dump was forced (:refreshed :config-widened |
   :stale-dump)."
  [project-id project-dir]
  (ports/-sync-source-paths! (adapters/resolve-source-path-sync) project-id project-dir))
;; The former sync-carto-source-roots! seam documented:
;; "Auto-materialize the resolved index-root union back into the project's own
;;  .hive-project.edn :carto :source-roots. Grow-only, on-change, never-throws."
;; Staging removed that write and its project-roots namespace; full and
;; incremental scans now sync only the LSP source paths above.


;; =============================================================================
;; Scan Progress (live per-project tick state)
;;
;; The scan pipeline takes 30s+ on mid-size projects (hive-knowledge ~31s for
;; 137 files). The status handler otherwise reports only {status, elapsed-ms}
;; while :running, which forces callers to poll blindly with no sense of
;; whether the scan is 10% or 90% done. `scan-progress` exposes per-project
;; counters + phase + phase-started-at so `handle-status` can merge a live
;; snapshot into its response and `derive-progress-view` can compute
;; pct/rate/ETA without calling the clock itself.
;;
;; Shape: {project-id {:files-seen N :files-total M :phase kw
;;                     :phase-started-at ms}}
;; Phases: :lsp :collect :index :kg :hashes :done (mirror scan-project! stages).
;; =============================================================================

;; Progress state lives in scan.progress (L4). Facade re-exports keep the FQNs
;; bound by handlers.core (mark-queued!/mark-throttled!/progress) + scan-project!
;; (reset-progress!/set-phase!/tick-files-seen!). Public/private mirror the
;; originals; the 3 scan-loop write ops become the IProgressSink surface @ step 22.
;; The scan-progress atom is NOT re-exported — the one test that pokes it derefs
;; #'scan.progress/scan-progress directly.
(defn- reset-progress!
  [project-id files-total]
  (ports/-reset-progress! (adapters/resolve-progress-sink) project-id files-total))
(defn mark-queued!
  [project-id position total]
  (ports/-mark-queued! (adapters/resolve-progress-sink) project-id position total))
(defn- set-phase!
  [project-id phase]
  (ports/-set-phase! (adapters/resolve-progress-sink) project-id phase))
(defn mark-throttled!
  ([project-id heap-pct]
   (mark-throttled! project-id heap-pct nil))
  ([project-id heap-pct wait-max-ms]
   (ports/-mark-throttled! (adapters/resolve-progress-sink) project-id heap-pct wait-max-ms)))
(defn- tick-files-seen!
  [project-id]
  (ports/-tick-files-seen! (adapters/resolve-progress-sink) project-id))
(defn progress
  [project-id]
  (ports/-progress (adapters/resolve-progress-sink) project-id))

(defn mark-started!
  "A worker claimed `project-id`'s scan: replace the dispatch-time `:queued`
   slot with `:starting` so a claimed scan never renders as queued."
  [project-id]
  (ports/-mark-started! (adapters/resolve-progress-sink) project-id))
(defn- begin-embedding!
  [project-id batch batches forms]
  (ports/-begin-embedding! (adapters/resolve-progress-sink) project-id batch batches forms))
(defn- plan-chunks!
  [project-id n]
  (ports/-plan-chunks! (adapters/resolve-progress-sink) project-id n))
(defn- tick-chunk!
  [project-id entries]
  (ports/-tick-chunk! (adapters/resolve-progress-sink) project-id entries))

(defn embedding-phase-fn
  "Wrap a scan's per-batch `embed-fn` so the progress slot reads `:embedding`
   (batch k of `n-batches`, with the batch's form count) while the embedder
   works, and returns to `:collect` once it answers. The phase is restored in
   a `finally`: an embed that throws must not leave the slot claiming an
   embed is in progress. `on-begin` / `on-end` are (fn [batch forms]) and
   (fn []) progress writers, injected so the wrapper is testable alone."
  [embed-fn on-begin on-end]
  (let [batch (atom 0)]
    (fn [entries]
      (on-begin (swap! batch inc) (count entries))
      (try (embed-fn entries)
           (finally (on-end))))))

;; -----------------------------------------------------------------------------
;; Pure derivation — testable without clock or atom access.
;;
;; Lings polling `status` previously read {:status :running :files-seen N
;; :files-total M :phase kw} and had to do the math to figure out progress
;; %, rate, and ETA. `derive-progress-view` computes those derived fields
;; plus a human-readable :message so the response is self-explanatory.
;; -----------------------------------------------------------------------------

;; =============================================================================
;; Project Resolution (portable — uses HCR project tree)
;; =============================================================================

;; =============================================================================
;; Content Hashing
;; =============================================================================

(def file-content-hash #'hashes/file-content-hash)

;; =============================================================================
;; Memory Entry Bridge (batch-optimized)
;; =============================================================================

;; compute-scope-tags + inject-scope-tags relocated to scan.adapters (L6) @
;; step 13; the IScopeResolver port lands @ step 18. The re-export shim keeps
;; the private FQN consumed by batch-add-memory-entries! (:scope-fn) and
;; resolve-store (:add!). compute-scope-tags is internal to scan.adapters now.
(def ^:private inject-scope-tags #'adapters/inject-scope-tags)

;; =============================================================================
;; Content-hash dedupe core (testable — inject all IO as deps)
;;
;; Every scan re-embeds every form even when content is unchanged. Before
;; chunking we consult find-duplicate keyed on [type content-hash project-id]
;; to skip embedding for entries whose content already lives in the :carto
;; slot, reusing the existing entry-id so downstream KG edges resolve.
;;
;; Pipeline (r/let-ok — errors short-circuit to nil at the edge):
;;   prepare  — materialize :id/:tags/:content-hash per entry (pure)
;;   split    — partition into :hits (reuse existing id) vs :misses (fresh)
;;   index    — batch-embed only the :misses (chunked, GPU-safe)
;;   merge    — assemble {qname -> entry-id} across hits + misses
;;   emit     — :carto/dedupe-stats {:hits N :misses M} for observability
;; =============================================================================

;; -----------------------------------------------------------------------------
;; Wrapper: resolve carto-facade bridges + event dispatch, delegate to core
;; -----------------------------------------------------------------------------

(defn- batch-add-memory-entries!
  "Batch-index collected entries to the :carto slot via carto-facade.

   Uses canonical (deterministic) ids: same (qname, project-id) => same
   id across runs. Existing snippets at the canonical id with identical
   content-hash are skipped (no re-embed); one that differs only in its
   `line:` tag gets a metadata-only position write (`*scan-position-writer*`);
   changed or absent content triggers a qdrant upsert that overwrites the
   payload at the same id.

   Injects the L6 adapter ports (adapters/*): an IEntryIndexer for the batch
   embed, a batch existing-row read, a content-hash fn, and a synchronous
   IEventSink for dedupe-stats. The chunk loop reports planned and indexed
   chunks to the progress sink, so `status` shows an embed's chunk counter.
   Returns {qualified-name -> entry-id}, carrying the dedupe core's
   {:inserted :updated :moved} counts as metadata."
  [entries-by-name project-id]
  (when-let [indexer (or *scan-entry-indexer* (adapters/resolve-entry-indexer))]
    (let [recorded? (or *scan-entry-indexer* *scan-find-existing*)]
      (batch-add-memory-entries-core*
        {:find-existing-fn       (or *scan-find-existing* (adapters/resolve-find-existing-fn))
         :find-existing-batch-fn (when-not recorded? (adapters/resolve-find-existing-batch-fn))
         :update-positions-fn    (or *scan-position-writer*
                                     (when-not recorded? (adapters/resolve-position-writer)))
         :index-fn               (partial ports/-index-chunk! indexer)
         :hash-fn                (adapters/resolve-hash-fn)
         :gen-id-fn              digest/generate-entry-id
         :scope-fn               inject-scope-tags
         :emit-fn                (adapters/resolve-emit-fn)
         :progress               {:on-plan  (fn [n] (plan-chunks! project-id n))
                                  :on-chunk (fn [n] (tick-chunk! project-id n))}}
        entries-by-name
        project-id))))

;; =============================================================================
;; KG Edge Bridge — composition root for the scan.edge-writer pipeline.
;; SlotEdgeTransactor (concrete ports/IEdgeTransactor) + resolve-edge-transact
;; relocated to scan.adapters (L6) @ step 13; they wire the :carto-slot writer
;; into edge-writer's DIP port. The write pipeline (write-edge-chunks! /
;; batch-add-kg-edges! / stream-edges!) lives in scan.edge-writer; the two
;; facade shims below keep the frozen private surface (FQN + arity) that
;; scan-project-core*'s edge closures and scan-edges-trifecta-test bind.
;; =============================================================================

(def ^:private resolve-edge-transact #'adapters/resolve-edge-transact)

(defn- batch-add-kg-edges!
  "Facade shim: inject the resolved `IEdgeTransactor` into the edge-writer
   pipeline. Kept at this FQN + [edge-maps scope] arity for scan-edges-trifecta
   backpressure tests. Impl: `scan.edge-writer/batch-add-kg-edges!`."
  [edge-maps scope]
  (edge-writer/batch-add-kg-edges! resolve-edge-transact edge-maps scope))

(defn- stream-edges!
  "Facade shim: inject the resolved `IEdgeTransactor` (lazily — a thunk) into the
   edge-writer pipeline. Kept at this FQN + [edge-seq scope] arity because
   scan-project-core*'s per-collector closures and scan-edges-trifecta-test's
   with-redefs bind it here. Impl: `scan.edge-writer/stream-edges!`."
  [edge-seq scope]
  (edge-writer/stream-edges! resolve-edge-transact edge-seq scope))

;; =============================================================================
;; Structural Analysis Bridge
;; get-outline relocated to scan.adapters (L6) @ step 16 as the
;; ports/IOutlineProvider bridge. The private re-export shim keeps the
;; scan/get-outline FQN that scan-edges-trifecta's with-scan-mocks redefs —
;; and the collect-file-entries shim below wraps THIS var into the provider,
;; so that mock still lands.
;; =============================================================================

(def ^:private get-outline #'adapters/get-outline)

;; =============================================================================
;; Form Signature Compression
;; =============================================================================

;; =============================================================================
;; Path Resolution
;; =============================================================================

(defn- make-path-remapper
  "Facade shim: inject DiskLocationResolver + FsProbe (ports/ILocationResolver,
   ports/IFileProbe) into scan.remap/make-path-remapper. Private at
   [project-id project-dir var-defs] arity for scan-project!/scan-files! and the
   scan-test / scan-edges-trifecta with-redefs seam."
  [project-id project-dir var-defs]
  (remap/make-path-remapper (adapters/->DiskLocationResolver)
                            (adapters/->FsProbe)
                            project-id project-dir var-defs))

(defn- kondo-call-site-usages
  "Best-effort exact source locations for LSP aggregate call rows.

   This is an adapter, not another call-graph authority: kondo only contributes
   a column after `scan.edge/enrich-call-graph-locations` proves identical
   caller/callee/file/line. Missing kondo, unreadable paths, or analyzer errors
   degrade to [], leaving the LSP aggregate relation intact. Tests may inject a
   plain usage fn through the incremental scan seams; no fake protocol exists
   because Carto has one real kondo adapter at this boundary."
  [paths]
  (let [paths (->> paths
                   (filter #(and (string? %) (.exists (java.io.File. ^String %))))
                   vec)]
    (if (empty? paths)
      []
      (let [analysis (kondo-cache/analyze paths)]
        (if (:error analysis)
          (do (log/debug "carto scan: kondo call-site enrichment unavailable:"
                         (:error analysis))
              [])
          (:var-usages analysis))))))

(defn- enrich-call-graph-locations
  "Normalize LSP rows, then enrich only source-located aggregates with exact
   kondo columns. Keeps canonical path/row normalization in `scan.edge` and
   keeps this composition root responsible for the effectful analyzer call."
  ([raw-call-graph remap paths usage-fn]
   (enrich-call-graph-locations raw-call-graph remap paths usage-fn nil))
  ([raw-call-graph remap paths usage-fn selected-files]
   (let [normalized (edge/normalize-call-graph raw-call-graph remap)
         scoped     (if (some? selected-files)
                      (edge/retain-call-graph-files normalized selected-files)
                      normalized)]
     (if (edge/needs-location-enrichment? scoped)
       (edge/enrich-call-graph-locations scoped (usage-fn paths))
       scoped))))

;; =============================================================================
;; Per-File Form Collector (pure — no persistence)
;; Impl relocated to scan.collect (L5, IOutlineProvider consumer) @ step 16.
;; The facade shim injects a StructuralOutlineProvider built over the
;; scan/get-outline var (above) so the with-scan-mocks redef of get-outline
;; still drives collection. Kept private + at [file-path ns-name] arity for
;; the scan-files! pull-batch call site.
;; =============================================================================

;; =============================================================================
;; KG Edge Collectors (pure — no persistence)
;; =============================================================================

(defn- collect-proto-edges
  "Facade shim: inject the SourceProtoGraphSource (ports/IProtoGraphSource) into
   the pure collector. Kept private + at [var-defs name->id] arity for
   scan-project!/scan-files!'s :collect-proto-fn closures and
   scan-edges-trifecta-test's resolve. Impl: scan.collect/collect-proto-edges."
  [var-defs name->id]
  (collect/collect-proto-edges (adapters/->SourceProtoGraphSource) var-defs name->id))

;; =============================================================================
;; Hash Storage — per-file entries (replaces old single-blob impl)
;;
;; One entry per file:
;;   :type     "snippet"
;;   :content  sha256-hex
;;   :tags     ["carto" "hash" "file:<path>"]
;; Upsert = find existing by "file:<path>" tag → delete-then-insert on mismatch.
;; Files absent from the input map are deleted (removal tracking).
;; Legacy blob entry tagged ["carto" "hashes"] is deleted on first write
;; (one-shot migration from old single-blob layout).
;; =============================================================================

(defn- pin-sentinel-if-needed!
  "Idempotent backend pin invoked after a successful carto upsert.
   Forwards to scan.sentinel-pin with the registry-backed ISentinelStore."
  []
  (sentinel-pin/pin-sentinel-if-needed! (adapters/->RegistrySentinelBackend)))

(defn store-hashes!
  "Store per-file content hashes. Replaces the old single-blob layout.

   file-hashes  — {file-path → sha256-hex} (the full desired state).
   project-id   — project scope.

   Semantics:
     - Each file becomes one carto snippet (tags include 'hash' + 'file:<path>').
     - Upsert by 'file:<path>' tag so repeated calls never duplicate.
     - Files in the store that are absent from the input map are deleted ONLY
       when an on-disk probe proves them gone; the rest are carried forward.
     - Any surviving legacy single-blob entry is deleted (one-shot migration).
     - On success, pins active :carto backend identity to the sentinel
       (idempotent; throws on backend mismatch — defense-in-depth).
     - Brings the staleness layer's stored-hash snapshot up to date
       (`hash-write-delta`): patched in place on success, dropped on a
       failure or a legacy migration (a failed pass may have written some).

   `opts` selects the TIER (see `hashes/store-hashes!*`); nil means the
   Clojure tier. `scan.polyglot.index` passes the polyglot tier so the two
   engines keep disjoint hash namespaces.

   Returns the summary map from store-hashes!* — including `:deleted-paths`,
   the set of files proven missing on disk (the input `reap-deleted-files!`
   expects) — or nil if carto-facade is unavailable."
  ([file-hashes project-id] (store-hashes! file-hashes project-id nil))
  ([file-hashes project-id opts]
  (if-let [store (adapters/resolve-store project-id)]
    (let [result (try
                   (hashes/store-hashes!* store file-hashes project-id opts)
                   (catch Exception e
                     (log/error "store-hashes! failed:" (ex-message e))
                     nil))]
      (stat-cache/patch-stored! project-id (:hash-tag opts)
                                (hashes/hash-write-delta file-hashes result))
      (when (some? result)
        (pin-sentinel-if-needed!))
      result)
    (do (log/warn "store-hashes!: carto-facade unavailable — skipping")
        nil))))

(def reap-deleted-files! #'reap/reap-deleted-files!)
(def indexed-files #'reap/indexed-files)
(def orphan-files #'reap/orphan-files)
(def reap-orphan-files! #'reap/reap-orphan-files!)
(def reap-vanished-files! #'reap/reap-vanished-files!)
(def reap-worktree-files! #'reap/reap-worktree-files!)
(def member-migration-plan #'reap/member-migration-plan)
(def reap-member-files! #'reap/reap-member-files!)
(def reap-stale-files! #'reap/reap-stale-files!)

;; =============================================================================
;; Cross-file Snippet Resolution (for incremental scan edges)
;; =============================================================================
;;
;; Bulk qn→entry-id resolution. The old per-qn implementation issued
;; one (limit 200) query per qn + linear filter, which is quadratic-ish on
;; large rescans. The new implementation groups qns by namespace and issues
;; exactly one query per distinct ns, building a single-pass {qn→id} index
;; from the returned entries' qn: tags.

(defn- resolve-existing-snippet-ids
  "Resolve a set of qualified names to existing carto snippet entry IDs.
   Returns {qn -> entry-id} for qns that are already indexed. Skips
   unresolvable qns (they may not have been scanned yet).

   Bulk-optimised: one narrow query-entries call per distinct namespace
   (not per qn), the K calls fanned out concurrently behind the vector-store
   gate (`snippet-fanout`), so the pass waits about one round trip, not K."
  [qn-set project-id]
  (if-let [qfn (adapters/resolve-bulk-query-fn)]
    (try
      (snippet-index/resolve-existing-snippet-ids* qfn qn-set project-id
                                                  {:fan-out snippet-fanout/fan-out})
      (catch Exception e
        (log/error "Bulk qn resolution failed:" (ex-message e))
        {}))
    {}))

;; =============================================================================
;; Bounded batch loop (testable core — all IO injected)
;;
;; Why: the old scan-project! pinned the WHOLE scope's live set in one `let`
;; (every form's content + all three edge vectors concatenated) and OOM-killed
;; the JVM on a 577-file scope. This core streams the embed phase in bounded
;; file-batches — accumulating only the small {qname->id} map — and writes each
;; edge collector's output separately (never concatenated). A mem-guard check
;; between batches throttles (:soft) or gracefully aborts (:hard) so the service
;; degrades to a partial result instead of dying. See mem-guard ns + plan.
;; =============================================================================

;; Batch-loop core lives in scan.loop (L3, heap-critical: collect->stream->DROP).
;; Re-export keeps the scan/scan-project-core* FQN that scan-project!/scan-files!
;; and scan-batch-loop-test bind. Public + arg-vector/return frozen.
(def scan-project-core* #'scan-loop/scan-project-core*)

;; =============================================================================
;; Public API
;; =============================================================================

(defn path-derived-ns
  "Fallback namespace for a source with no ns form. Strip through the nearest
   conventional source root, including roots nested under a module directory;
   translate JVM filename underscores back to namespace dashes. If no source
   root is known, keep the project-relative path as the pseudo-namespace."
  [file project-dir]
  (let [s (str file)
        prefix (str project-dir "/")
        rel (if (and project-dir (str/starts-with? s prefix))
              (subs s (count prefix))
              s)
        segs (-> rel (str/replace #"\.[^./]+$" "") (str/split #"/"))
        source-root? #{"src" "resources" "test" "dev"}
        root-index (last (keep-indexed (fn [i segment]
                                         (when (source-root? segment) i))
                                       (butlast segs)))
        segs (if (some? root-index) (drop (inc root-index) segs) segs)]
    (when (seq segs)
      (str/join "." (map #(str/replace % "_" "-") segs)))))

(defn cljel-file->ns
  "NS string for a .cljel FILE under PROJECT-DIR: the real (ns ...) name if
   present (line-anchored), else a path-derived pseudo-namespace (source root
   stripped, '/'->'.', extension dropped, dashes kept) so ns-less runtime
   sources stay indexed + qn-addressable.

   The same fs-walk discovery also uses this for .cljr and for degraded
   source-only Clojure scans. Parse namespace metadata rather than assuming
   the symbol immediately follows `ns`; multi-module projects can put src/test
   below a module directory instead of directly below PROJECT-DIR."
  [file project-dir]
  (or (r/rescue nil
        (:ns-name (ns-context/ns-context (slurp file))))
      (path-derived-ns file project-dir)))

;; LSP/classpath analysis resolution (time-boxed resolve, failure diagnostic,
;; empty-analysis guard, classpath-degradation provenance, and the private
;; lsp-resolve-timeout-ms time-box with its CARTO_LSP_RESOLVE_TIMEOUT_MS env
;; override) lives in scan.analysis (an earlier bug report, first
;; slice). These public aliases keep the scan/<fn> FQNs bound for scan-project!,
;; the handlers and the tests' with-redefs seams.
(def analysis-failure-diagnostic #'analysis/analysis-failure-diagnostic)
(def analysis-result-or-failure #'analysis/analysis-result-or-failure)
(def classpath-degradation #'analysis/classpath-degradation)
(def resolve-lsp-data-timeboxed #'analysis/resolve-lsp-data-timeboxed)

(declare collect-edn-edges)
(declare scan-files! scan-project-full! default-seams)


;; Worktree-delta indexing lives in scan.worktree (split item 4 of
;; an earlier bug report). Keep these original FQNs and visibility;
;; the private alias is retained for callers that resolve it dynamically.
#_{:clj-kondo/ignore [:unused-private-var]}
(def ^:private clojure-tier-path? #'worktree/clojure-tier-path?)

(def worktree-tier-note #'worktree/worktree-tier-note)

(def scan-worktree-delta! #'worktree/scan-worktree-delta!)

(defn scan-project!
  "Scan a scope. A linked git WORKTREE of the project it declares is indexed
   as the delta over its parent (`scan-worktree-delta!`); every other scope
   runs the full pipeline (`scan-project-full!`). One entry point, so the
   scan handler, `auto` and the tests keep calling the verb they always did.

   A full scan runs with the scan-lifetime outline cache open: the kondo pass
   outlines each file for caller attribution and the parser pool TAKES that
   same outline for snippet collection, so a file is outlined once, not twice
   (scan.outline-cache; ledger H3).

   A scan rebuilds the scope's projection from scratch, so it first drops
   the scope's early-cutoff checkpoints and its cached HIGH prep
   (`scan.cutoff/forget-project!`, `scope-prep/forget-dir!`): no later
   `scan-files!` is cut off against a projection made before it.

   Input:  {:scope str :ports map?}
   Output: `scan-project-full!`'s report, plus `:worktree` for a worktree."
  [{:keys [scope] :as params}]
  (let [resolved ((or (get-in params [:ports :scope-resolver-fn])
                      carto-config/resolve-scan-scope) scope)]
    (scan-cutoff/forget-project! (:project-id resolved))
    (scope-prep/forget-dir! (:project-dir resolved))
    (if (:worktree resolved)
      (scan-worktree-delta! params resolved)
      (outline-cache/with-scan-cache
        (scan-project-full! params)))))

;; =============================================================================
;; Full scan stages
;;
;; scan-project-full! threads one context map through these stages. Each stage
;; reads keys and assocs new ones; effectful stages end in `!`.
;; =============================================================================

(defn- port
  "The `k` seam of `ports`, else `default`."
  [ports k default]
  (or (get ports k) default))

(defn- full-scan-context!
  "Resolve ports and scope. Returns the seed context
   {:scope :kondo-union-opts :ports :project-id :project-dir :file-probe}."
  [{:keys [scope kondo-union-opts ports]}]
  (let [ports (merge (assoc (default-seams)
                            :lsp-data-fn #(adapters/gated-lsp-data resolve-lsp-data-timeboxed %))
                     ports)
        {:keys [project-id project-dir]}
        ((port ports :scope-resolver-fn carto-config/resolve-scan-scope) scope)]
    {:scope            scope
     :kondo-union-opts kondo-union-opts
     :ports            ports
     :project-id       project-id
     :project-dir      project-dir
     :file-probe       (port ports :file-probe (adapters/->FsProbe))}))

(defn- sync-scan-sources!
  "Sync LSP source paths for the context's project. Returns ctx."
  [{:keys [ports project-id project-dir] :as ctx}]
  (if-let [source-sync (:source-path-sync ports)]
    (ports/-sync-source-paths! source-sync project-id project-dir)
    (sync-source-paths! project-id project-dir))
  ctx)

(defn- begin-scan!
  "Stamp :scan-start, reset progress to the :lsp phase, register macro grammars
   and start the kondo prefetch. Adds :scan-start :dependency-entries
   :kondo-prefetch."
  [{:keys [ports project-id project-dir file-probe kondo-union-opts] :as ctx}]
  (let [scan-start (java.util.Date.)]
    (reset-progress! project-id 0)
    (set-phase! project-id :lsp)
    (let [dependency-entries ((port ports :dependency-entries-fn
                                    dependency-semantics/project->dependency-entries)
                              project-dir)]
      ((port ports :register-grammars-fn macro-semantics/register-for-scope!)
       {:project-dir project-dir :dependency-entries dependency-entries})
      (assoc ctx
             :scan-start scan-start
             :dependency-entries dependency-entries
             :kondo-prefetch (kondo-union/prefetch
                              (ports/-list-source-files file-probe project-dir ext/lsp-source-exts)
                              (:resolve-fn kondo-union-opts))))))

(defn- analyse-lsp!
  "Resolve LSP analysis. Adds :lsp-result :classpath-note :degraded? :lsp-data
   and :disk-clj? (whether clj sources exist on disk)."
  [{:keys [ports project-dir file-probe kondo-prefetch] :as ctx}]
  (let [disk-clj?  (ports/-project-has-clj-sources? file-probe project-dir)
        lsp-result (analysis-result-or-failure
                    ((:lsp-data-fn ports) {:project-root project-dir :kondo-prefetch kondo-prefetch})
                    disk-clj?)
        degraded?  (boolean (:error lsp-result))]
    (assoc ctx
           :lsp-result     lsp-result
           :disk-clj?      disk-clj?
           :degraded?      degraded?
           :lsp-data       (if degraded? {:var-defs [] :call-graph [] :ns-graph []} lsp-result)
           :classpath-note (when-not degraded?
                             (classpath-degradation
                              lsp-result
                              ((port ports :sidecar-degradation-fn adapters/sidecar-degradation)
                               project-dir))))))

(defn- no-sources-report!
  "The early-return report for a degraded scan with no clj sources on disk;
   cancels the kondo prefetch."
  [{:keys [project-id lsp-result kondo-prefetch]}]
  (let [{:keys [analysis-failure warning]} (analysis-failure-diagnostic project-id lsp-result)]
    (kondo-union/cancel-prefetch! kondo-prefetch)
    (kondo-union/merge-into-result
     {:snippets 0 :edges 0 :files 0
      :analysis-failure analysis-failure
      :errors   [(:error lsp-result)]
      :warnings [warning "degraded scan: no .clj sources found on disk"]}
     (kondo-union/report {:status :ok :call-graph [] :var-defs []}))))

(defn- require-clj-sources
  "Result: ok ctx unless the scan is degraded with no clj sources on disk, in
   which case err :scan/no-clj-sources carrying the early-return :report."
  [{:keys [degraded? disk-clj?] :as ctx}]
  (if (and degraded? (not disk-clj?))
    (r/err :scan/no-clj-sources {:report (no-sources-report! ctx)})
    (r/ok ctx)))

(defn- resolve-call-graph
  "Remap var-defs and locate LSP call sites. Adds :var-defs :remap
   :kondo-paths :call-graph."
  [{:keys [ports project-id project-dir lsp-data] :as ctx}]
  (let [var-defs    (:var-defs lsp-data)
        remap       ((:remap-fn ports) project-id project-dir var-defs)
        kondo-paths (or (search-paths/scope->search-paths project-dir) [project-dir])]
    (assoc ctx
           :var-defs    var-defs
           :remap       remap
           :kondo-paths kondo-paths
           :call-graph  (enrich-call-graph-locations (:call-graph lsp-data) remap
                                                     kondo-paths (:call-site-usages-fn ports)))))

(defn- discover-files
  "Discover clj, fs-walked, source-only and edn files. Adds :by-file
   :fs-walked-fns :source-fns :edn-fns :file-ns."
  [{:keys [project-dir file-probe var-defs remap degraded?] :as ctx}]
  (let [exists?       #(ports/-exists? file-probe %)
        file->ns      (fn [f] (cljel-file->ns f project-dir))
        by-file       (discovery/clj-by-file {:var-defs var-defs :remap remap
                                              :uri->path file-uri->path
                                              :exists-fn exists?})
        clj-file-ns   (discovery/by-file->file-ns by-file)
        fs-walked-fns (discovery/discover-fs-walked
                       {:candidates (ports/-list-source-files file-probe project-dir
                                                              ext/fs-walked-source-exts)
                        :existing-file-ns clj-file-ns
                        :ns-fn file->ns})
        source-fns    (when degraded?
                        (discovery/discover-missed-clj
                         {:candidates (ports/-list-source-files file-probe project-dir
                                                                ext/lsp-source-exts)
                          :existing-file-ns clj-file-ns
                          :exists-fn exists?
                          :clj-ns-fn file->ns}))
        kept-ns       (discovery/reject-ignored project-dir
                                                (merge fs-walked-fns source-fns clj-file-ns))
        edn-fns       (discovery/discover-edn
                       {:candidates (ports/-list-edn-files file-probe project-dir)
                        :existing-file-ns kept-ns :project-dir project-dir :byte-cap? false})]
    (assoc ctx
           :by-file       by-file
           :fs-walked-fns fs-walked-fns
           :source-fns    source-fns
           :edn-fns       edn-fns
           :file-ns       (merge edn-fns kept-ns))))

(defn- publish-file-total!
  "Publish the discovered file count and enter the :analysis phase. Returns ctx."
  [{:keys [project-id file-ns] :as ctx}]
  (reset-progress! project-id (count file-ns))
  (set-phase! project-id :analysis)
  ctx)

(defn- discovered-file-hashes
  "Content hashes of every discovered file, restricted to the indexed files.
   Adds :file-hashes."
  [{:keys [ports by-file source-fns fs-walked-fns edn-fns file-ns] :as ctx}]
  (let [content-hash (port ports :content-hash-fn file-content-hash)
        hashes-for   #(discovery/file-hashes-for {:files (keys %) :content-hash content-hash})]
    (assoc ctx :file-hashes
           (-> (merge (hashes-for by-file) (hashes-for source-fns)
                      (hashes-for fs-walked-fns) (hashes-for edn-fns))
               (select-keys (keys file-ns))))))

(defn- union-kondo-analysis
  "Run the bounded kondo pass and union its call sites. Adds :kondo-analysis
   :kondo-report and replaces :call-graph."
  [{:keys [ports file-ns remap kondo-paths kondo-union-opts kondo-prefetch call-graph] :as ctx}]
  (let [analysis (kondo-union/analyze
                  (keys file-ns)
                  #(enrich-call-graph-locations % remap kondo-paths (:call-site-usages-fn ports))
                  (assoc kondo-union-opts :prefetched kondo-prefetch))]
    (assoc ctx
           :kondo-analysis analysis
           :kondo-report   (kondo-union/report analysis)
           :call-graph     (edge/union-call-graph call-graph (:call-graph analysis)))))

(defn- promote-method-defs
  "Per-file var-defs with missing protocol methods promoted. Adds :method-by-file."
  [{:keys [var-defs kondo-analysis remap file-ns] :as ctx}]
  (let [kondo-defs (:var-defs kondo-analysis)]
    (assoc ctx :method-by-file
           (discovery/clj-by-file
            {:var-defs (collect/promote-protocol-method-defs
                        (collect/fill-protocol-method-arglists var-defs kondo-defs)
                        kondo-defs)
             :remap remap :uri->path file-uri->path
             :file-set (set (keys file-ns))}))))

(defn- build-scan-collectors!
  "Build the edge collectors and re-publish the file count. Adds :collectors."
  [{:keys [ports project-id call-graph var-defs file-ns kondo-analysis fs-walked-fns edn-fns] :as ctx}]
  (let [collectors ((port ports :collectors-fn collectors/build-collectors)
                    {:call-graph call-graph :var-defs var-defs :file-ns file-ns
                     :protocol-method-defs (:var-defs kondo-analysis)
                     :fs-walked-fns fs-walked-fns :edn-trees-data (discovery/edn-trees edn-fns)
                     :collect-call collect-call-edges :collect-proto collect-proto-edges
                     :collect-edn collect-edn-edges})]
    (reset-progress! project-id (count file-ns))
    (assoc ctx :collectors collectors)))

(defn- batch-plan
  "File batch size and batch count. Adds :fbs :n-batches."
  [{:keys [file-ns dependency-entries] :as ctx}]
  (let [fbs (max 1 (carto-config/file-batch-size))]
    (assoc ctx
           :fbs fbs
           :n-batches (+ (if (seq dependency-entries) 1 0)
                         (max 1 (long (Math/ceil (/ (double (max 1 (count file-ns))) fbs))))))))

(defn- enrich-reply
  "Merge the promoted var-defs of `reply`'s file into its entries; non-ok
   replies pass through."
  [method-by-file file-ns reply]
  (let [fp (:file reply)]
    (if (= :result/ok (:adt/variant reply))
      (update reply :entries collect/merge-var-def-entries
              (get method-by-file fp) fp (get file-ns fp))
      reply)))

(defn- drain-replies!
  "Drain `chs` in order, ticking progress per reply, into one merged batch."
  [{:keys [ports project-id method-by-file file-ns]} chs]
  (let [drain (port ports :parser-drain-fn async/<!!)]
    (reduce (fn [acc ch]
              (let [reply (drain ch)]
                (tick-files-seen! project-id)
                (merge-parser-reply acc (enrich-reply method-by-file file-ns reply))))
            {:entries {} :errors []}
            chs)))

(defn- pull-file-batch!
  "Submit the next `fbs` files under `cursor` to the parser pool and drain
   them; nil when no file is left."
  [{:keys [ports fbs] :as ctx} parser-pool cursor]
  (let [files (take fbs @cursor)
        chs   (when (seq files)
                ((port ports :parser-submit-fn pool/submit-batch!) parser-pool files))]
    (when (seq chs)
      (swap! cursor #(vec (drop fbs %)))
      (drain-replies! ctx chs))))

(defn- batch-puller!
  "Start the parser pool. Adds :cursor (atom over files still to parse) and
   :pull-batch (a fn yielding the dependency batch first, then file batches)."
  [{:keys [ports file-ns dependency-entries] :as ctx}]
  (let [dependency-batch (atom (when (seq dependency-entries)
                                 {:entries dependency-entries :errors []}))
        parser-pool      ((port ports :parser-pool-fn pool-lifecycle/ensure-started!))
        cursor           (atom (vec file-ns))]
    (assoc ctx
           :cursor cursor
           :pull-batch (fn []
                         (if-let [batch @dependency-batch]
                           (do (reset! dependency-batch nil) batch)
                           (pull-file-batch! ctx parser-pool cursor))))))

(defn- core-options
  "The scan-project-core* option map for ctx."
  [{:keys [ports project-id collectors pull-batch n-batches]}]
  (let [wm (carto-config/heap-watermarks)]
    (merge collectors
           {:pull-batch-fn   pull-batch
            :embed-fn        (embedding-phase-fn
                              (fn [entries] (or ((:embed-fn ports) entries project-id) {}))
                              (fn [k forms] (begin-embedding! project-id k n-batches forms))
                              (fn [] (set-phase! project-id :collect)))
            :mem-check-fn    (port ports :mem-check-fn (fn [prev] (heap-pressure/check prev wm)))
            :throttle-fn     (fn [] (Thread/sleep 50))
            :write-edges-fn  (fn [edge-seq] ((:edge-writer-fn ports) edge-seq project-id))
            :transactor-present-fn (port ports :transactor-present-fn
                                         (fn [] (some? (resolve-edge-transact))))
            :sleep-fn        (fn [ms] (Thread/sleep (long ms)))
            :max-attempts    edge-policy/default-max-attempts
            :backoff-ms      edge-policy/default-backoff-ms
            :set-phase-fn    (fn [phase] (set-phase! project-id phase))
            :n-batches       n-batches})))

(defn- run-core!
  "Run the collect/index/edge core. Adds :core-r :outcome :write-ok?; drops
   unpulled files after an abort."
  [{:keys [project-id cursor] :as ctx}]
  (set-phase! project-id :collect)
  (let [core-r  (scan-project-core* (core-options ctx))
        outcome (:edge-write-outcome core-r)]
    (when (:aborted? core-r)
      (reset! cursor []))
    (assoc ctx
           :core-r    core-r
           :outcome   outcome
           :write-ok? (edge-policy/reconcile-ok? outcome))))

(defn- persist-hashes!
  "Store hashes of certified files and reap vanished files. Adds
   :fresh-hashes :withheld :reaped."
  [{:keys [ports project-id project-dir file-hashes core-r] :as ctx}]
  (set-phase! project-id :hashes)
  (let [fresh-hashes (select-keys file-hashes (or (:certified-files core-r) #{}))
        stored       ((port ports :store-hashes-fn store-hashes!) fresh-hashes project-id)]
    (assoc ctx
           :fresh-hashes fresh-hashes
           :withheld     (- (count file-hashes) (count fresh-hashes))
           :reaped       ((port ports :reap-stale-files-fn reap-stale-files!)
                          project-id project-dir stored))))

(defn- scan-diagnostics
  "Assemble the scan diagnostics. Adds :diag."
  [{:keys [scope project-id project-dir file-probe file-ns call-graph core-r] :as ctx}]
  (let [n-files (count file-ns)]
    (assoc ctx :diag
           (result/assemble-diagnostics
            {:kind :scan :files n-files :forms (count (:all-ids core-r))
             :edges (:edge-count core-r) :collected-edges (:collected-edges core-r)
             :call-graph-input-size (count call-graph)
             :requested-scope scope
             :project-dir project-dir
             :project-id project-id
             :project-root-scope (carto-scope/ancestor-project-id project-dir)
             :disk-clj? (when (zero? n-files)
                          (ports/-project-has-clj-sources? file-probe project-dir))
             :core-r core-r :split-cljel? true}))))

(defn- reconcile-scan!
  "Sweep edges not re-verified since :scan-start. Adds :reconciled and sets
   the post-edge phase."
  [{:keys [ports project-id scan-start core-r outcome write-ok?] :as ctx}]
  (let [reconciled ((port ports :reconcile-fn result/reconcile!)
                    {:mode :full :project-id project-id
                     :scan-start scan-start :aborted? (:aborted? core-r)
                     :legacy-aggregate-ids (:legacy-aggregate-ids core-r)
                     :legacy-aggregate-locations (:legacy-aggregate-locations core-r)
                     :write-ok? write-ok?})]
    (set-phase! project-id (edge-phase-done-phase outcome))
    (assoc ctx :reconciled reconciled)))

(defn- reconcile-snippets-count!
  "Reconcile snippet rows against the qns this scan kept."
  [{:keys [ports project-id core-r write-ok?]}]
  ((port ports :reconcile-snippets-fn result/reconcile-snippets!)
   {:project-id project-id
    :keep-qns   (keys (:all-ids core-r))
    :aborted?   (:aborted? core-r)
    :write-ok?  write-ok?}))

(defn- full-scan-counts!
  "The file, hash, reap and snippet-reconcile counts of the report."
  [{:keys [file-ns fresh-hashes withheld reaped] :as ctx}]
  {:files                   (count file-ns)
   :hashes                  (count fresh-hashes)
   :hashes-withheld         withheld
   :deleted-files           (:deleted-files reaped)
   :orphan-files            (:orphan-files reaped)
   :deleted-retracted       (:retracted reaped)
   :deleted-edges-retracted (:edges-retracted reaped)
   :snippets-reconciled     (reconcile-snippets-count! ctx)})

(defn- annotate-classpath
  "Add the classpath degradation note to `report`."
  [report {:keys [degraded log-path warnings]}]
  (-> report
      (assoc :degraded degraded :log-path log-path)
      (update :warnings (fnil into []) warnings)))

(defn- annotate-source-only
  "Mark `report` as a source-only scan with its analysis failure."
  [report project-id lsp-result]
  (let [{:keys [analysis-failure warning]} (analysis-failure-diagnostic project-id lsp-result)]
    (-> report
        (assoc :degraded :source-only :analysis-failure analysis-failure)
        (update :warnings (fnil conj []) warning))))

(defn- full-scan-report!
  "The scan-project-full! output map for a completed ctx."
  [{:keys [project-id lsp-result classpath-note degraded? core-r diag reconciled kondo-report] :as ctx}]
  (kondo-union/merge-into-result
   (cond-> (merge (result/assemble core-r diag reconciled) (full-scan-counts! ctx))
     (:analysis-source lsp-result) (assoc :analysis-source (:analysis-source lsp-result))
     classpath-note                (annotate-classpath classpath-note)
     degraded?                     (annotate-source-only project-id lsp-result))
   kondo-report))

(defn- index-full-scan!
  "Discover, analyse, index and reconcile a scope that has sources. Returns
   the scan report."
  [ctx]
  (-> ctx
      resolve-call-graph
      discover-files
      publish-file-total!
      discovered-file-hashes
      union-kondo-analysis
      promote-method-defs
      build-scan-collectors!
      batch-plan
      batch-puller!
      run-core!
      persist-hashes!
      scan-diagnostics
      reconcile-scan!
      full-scan-report!))

(defn scan-project-full!
  "Full scan pipeline: LSP data -> structural analysis -> snippet memories + KG edges.

   Stages: resolve scope -> sync source paths -> begin (progress, grammars,
   kondo prefetch) -> LSP analysis -> discover files -> hash -> kondo union ->
   collectors -> warm-pool parse + index + edge write -> certified hashes ->
   reconcile -> report.

   A degraded scan (LSP failed) with no clj sources on disk returns the early
   report {:snippets 0 :edges 0 :files 0 :analysis-failure :errors :warnings
   :kondo-union}. Otherwise LSP failure falls back to source-only indexing and
   the report carries :degraded :source-only and its :analysis-failure.

   cljel and .edn files are fs-walked in; a `.hive-project.edn` :carto
   :ignore list suppresses matching files across all dialects.

   An incomplete edge write is retried per scan.edge-policy; if it stays
   incomplete the reconcile sweep is skipped and the scope is marked for
   rescan. Hash rows are written only for files whose forms this pass
   landed; :hashes-withheld counts the rest. The kondo pass outcome is
   reported as :kondo-union {:status :ok|:timeout|:error}.

   Input:  {:scope str (project-id, default: hive-mcp)
            :ports map? (optional scan IO seams; :parser-pool-fn,
             :parser-submit-fn and :parser-drain-fn replace the warm pool;
             :outline-provider belongs to incremental scan only)
            :kondo-union-opts {:resolve-fn :timeout-ms}? (the kondo pass's
            seams, `kondo-union/analyze` opts; production passes none)}
   Output: {:snippets N :edges N :files N :hashes N :hashes-withheld N
            :needs-rescan bool :kondo-union {:status kw}
            :errors [str] :warnings [str]}"
  [params]
  (let [outcome (-> (full-scan-context! params)
                    sync-scan-sources!
                    begin-scan!
                    analyse-lsp!
                    require-clj-sources
                    (r/map-ok index-full-scan!))]
    (if (r/ok? outcome)
      (:ok outcome)
      (:report outcome))))

(defn- default-seams
  "Production seam bundle for the scan roots: {:lsp-data-fn :remap-fn
   :call-site-usages-fn :outline-provider :embed-fn :edge-writer-fn
   :snippet-resolver-fn}."
  []
  {:lsp-data-fn         contracts/resolve-lsp-data
   :remap-fn            make-path-remapper
   :call-site-usages-fn kondo-call-site-usages
   :outline-provider    (adapters/->StructuralOutlineProvider get-outline)
   :embed-fn            batch-add-memory-entries!
   :edge-writer-fn      stream-edges!
   :snippet-resolver-fn resolve-existing-snippet-ids
   :projection-checkpoint scan-cutoff/default-checkpoint})

;; Kondo-first incremental analysis (incremental-lsp-timeout-ms, timed!,
;; kondo-first-analysis, kondo-first-lsp-data) lives in
;; scan.incremental-analysis (an earlier bug report, second slice).
;; Docstrings moved verbatim with the bodies; these aliases keep the original
;; FQNs and visibility for scan-files!, scan-latency-test and
;; scan-phase-status-test.
(def timed! #'incremental-analysis/timed!)

(def kondo-first-analysis #'incremental-analysis/kondo-first-analysis)

(def ^:private collect-parallelism
  "Collect-phase parse parallelism: CARTO_COLLECT_PARALLELISM, else cores-1."
  (or (r/rescue nil (some-> (System/getenv "CARTO_COLLECT_PARALLELISM") parse-long))
      (parallel/default-parallelism)))

(def ^:private kondo-first-lsp-data #'incremental-analysis/kondo-first-lsp-data)

(defn- sidecar-dump-token
  "Timestamp of the sidecar dump PROJECT-DIR's analysis is served from, or
   nil: a dump refreshed or reset under the cached source-path sync makes the
   sync run again."
  [project-dir]
  (r/rescue nil
    (when-let [pid-for (adapters/resolve-fn 'lsp-mcp.cache/project-id-for)]
      (when-let [read-meta (adapters/resolve-fn 'lsp-mcp.cache/read-meta)]
        (some-> (pid-for project-dir) read-meta :timestamp)))))

(defn- incremental-source-sync!
  "HIGH-durability source-path sync: once per project config hash and
   sidecar dump."
  [{:keys [ports project-id project-dir kg-stage]}]
  (kg-stage/timed* kg-stage :source-sync
    #(let [source-sync (:source-path-sync ports)]
       (scope-prep/once! :source-sync project-dir
                         [(or source-sync sync-source-paths!)
                          (when-not source-sync (sidecar-dump-token project-dir))]
                         (fn []
                           (if source-sync
                             (ports/-sync-source-paths! source-sync project-id project-dir)
                             (sync-source-paths! project-id project-dir)))))))

(defn- incremental-analysis!
  "kondo over the pass's files, or nothing when the pass is cut off."
  [{:keys [ports files project-dir timings kg-stage cutoff]}]
  (when-not (:cutoff? cutoff)
    (let [lsp-data (kg-stage/timed* kg-stage :analysis
                     #(timed! timings :analysis-ms
                              (fn [] ((:lsp-data-fn ports)
                                      {:project-root project-dir :files files}))))]
      (swap! timings merge (:analysis-timings lsp-data))
      lsp-data)))

(def ^:private projection-code
  "The vars whose code decides what a pass projects. A hot reload of any of
   their namespaces rebinds them to new fns, which changes
   `projection-stamp`, so no file is cut off against a projection the old
   code made."
  [#'collect/collect-file-entries
   #'collectors/build-collectors #'edge-writer/stream-edges!
   #'macro-semantics/register-for-scope! #'dependency-semantics/project->entries])

(defn- projection-stamp
  "What a projection of a file under PROJECT-DIR depends on besides its
   bytes: the project config hash, the projection-code epoch and the
   macro-grammar registry generation. A checkpoint recorded under another
   stamp never cuts a pass off (`scan.cutoff`)."
  [project-dir]
  [(scope-roots/config-hash project-dir)
   (hash (mapv #(System/identityHashCode (deref %)) projection-code))
   (macro-semantics/generation)])

(defn- incremental-scan-context
  "Collect scope, ports, source analysis, and timing state for one rescan."
  [{:keys [scope files ports kg-stage force?]}]
  (let [t-start (System/nanoTime)
        {:keys [project-id project-dir]}
        (if-let [resolver (:scope-resolver-fn ports)]
          (resolver scope)
          (scope-roots/cached-scan-scope scope carto-config/resolve-scan-scope))
        effective-ports (or ports (assoc (default-seams)
                                         :lsp-data-fn kondo-first-lsp-data))
        base {:t-start t-start :timings (atom {}) :project-id project-id
              :project-dir project-dir :ports effective-ports :files files
              :file-probe (or (:file-probe effective-ports) (adapters/->FsProbe))
              :parallelism (long (or (:collect-parallelism effective-ports)
                                     collect-parallelism))
              :scan-start (java.util.Date.) :kg-stage kg-stage
              :cutoff (scan-cutoff/plan (:projection-checkpoint effective-ports)
                                        project-id files
                                        {:stamp (projection-stamp project-dir)
                                         :force? force?})}]
    (incremental-source-sync! base)
    (let [lsp-data (incremental-analysis! base)]
      (assoc base :lsp-data lsp-data :deferred (:lsp-deferred lsp-data)))))

(defn- finish-incremental-scan
  [{:keys [timings t-start]} response]
  (assoc response :timings
         (assoc @timings :total-ms
                (quot (- (System/nanoTime) t-start) 1000000))))

(defn- analysis-error-response [{:keys [lsp-data]}]
  (when (:error lsp-data)
    {:snippets 0 :edges 0 :updated-files 0
     :errors [(:error lsp-data)] :warnings []}))

(defn- discover-incremental-files
  "Collect the selected source files and their normalized call graph."
  [{:keys [project-id project-dir ports files lsp-data file-probe]}]
  (let [var-defs (:var-defs lsp-data)
        remap ((:remap-fn ports) project-id project-dir var-defs)
        usage-fn (or (:call-site-usages-fn ports) kondo-call-site-usages)
        call-graph (enrich-call-graph-locations
                    (:call-graph lsp-data) remap files usage-fn (set files))
        by-file (discovery/clj-by-file
                 {:var-defs var-defs :remap remap :uri->path file-uri->path
                  :file-set (set files) :exists-fn #(ports/-exists? file-probe %)})
        clj-file-ns (discovery/by-file->file-ns by-file)
        missed-fns (discovery/discover-missed-clj
                    {:candidates files :existing-file-ns clj-file-ns
                     :exists-fn #(ports/-exists? file-probe %)
                     :clj-ns-fn #(cljel-file->ns % project-dir)})
        fs-walked-fns (discovery/discover-fs-walked
                       {:candidates (filter #(some (partial str/ends-with? %)
                                                   ext/fs-walked-source-exts) files)
                        :existing-file-ns clj-file-ns
                        :ns-fn #(cljel-file->ns % project-dir)})
        kept-ns (discovery/reject-ignored
                 project-dir (merge fs-walked-fns missed-fns clj-file-ns))
        edn-fns (discovery/discover-edn
                 {:candidates files :existing-file-ns kept-ns
                  :project-dir project-dir :byte-cap? true})]
    {:call-graph call-graph :var-defs var-defs :by-file by-file
     :missed-fns missed-fns :fs-walked-fns fs-walked-fns :edn-fns edn-fns
     :file-ns (merge edn-fns kept-ns)}))

(defn- incremental-project-prep
  "HIGH-durability prep (dependency entries, macro grammars): once per project
   config hash and provider, answered from memory on a source-only revision.
   The grammar registration is also keyed by the registry's generation, so a
   reset or reloaded registry is filled again."
  [{:keys [project-dir ports kg-stage]}]
  (let [dep-fn (or (:dependency-entries-fn ports) dependency-semantics/project->entries)
        reg-fn (or (:register-grammars-fn ports) macro-semantics/register-for-scope!)
        entries (kg-stage/timed* kg-stage :dependency-entries
                  #(scope-prep/once! :dependency-entries project-dir dep-fn
                                     (fn [] (dep-fn project-dir))))]
    (kg-stage/timed* kg-stage :register-grammars
      #(scope-prep/once! :register-grammars project-dir [reg-fn (macro-semantics/generation)]
                         (fn [] (reg-fn {:project-dir project-dir
                                         :dependency-entries entries}))))
    entries))

(defn- prepare-incremental-pipeline
  [{:keys [project-id ports kg-stage] :as context}
   {:keys [file-ns] :as discovery}]
  (reset-progress! project-id (count file-ns))
  (let [pipeline (kg-stage/timed* kg-stage :collectors
                   #((or (:collectors-fn ports) collectors/build-collectors)
                     {:call-graph (:call-graph discovery)
                      :var-defs (:var-defs discovery) :file-ns file-ns
                      :protocol-method-defs (mapcat val (:by-file discovery))
                      :fs-walked-fns (:fs-walked-fns discovery)
                      :edn-trees-data (discovery/edn-trees (:edn-fns discovery))
                      :collect-call collect-call-edges
                      :collect-proto collect-proto-edges
                      :collect-edn collect-edn-edges}))
        dependency-entries (incremental-project-prep context)]
    {:collectors pipeline :dependency-entries dependency-entries
     :n-batches (+ (if (seq dependency-entries) 1 0)
                   (max 1 (long (Math/ceil
                                 (/ (double (max 1 (count file-ns)))
                                    (max 1 (carto-config/file-batch-size)))))))
     :file-qns (atom {}) :miss-counts (atom {:inserted 0 :updated 0})
     :context context :discovery discovery}))

(defn- fold-parsed-file [file-qns acc [fp collected]]
  (if (parallel/error? collected)
    (let [e (::parallel/error collected)]
      (log/debug "Cartography rescan failed:" fp (ex-message e))
      (update acc :errors conj (str fp ": " (or (ex-message e) e))))
    (do (swap! file-qns assoc fp (set (keys collected)))
        (merge-collected-file acc fp collected))))

(defn- pull-source-batch
  [{:keys [context discovery file-qns]} cursor fbs]
  (let [pairs (vec (take fbs @cursor))]
    (when (seq pairs)
      (swap! cursor #(seq (drop fbs %)))
      (let [{:keys [ports timings parallelism]} context
            parse-one (fn [[fp ns-name]]
                        (collect/collect-file-entries
                         (:outline-provider ports) fp ns-name
                         (get (:by-file discovery) fp)))
            parsed (timed! timings :parse-ms
                           #(parallel/bounded-pmap parallelism parse-one pairs))]
        (reduce (partial fold-parsed-file file-qns)
                {:entries {} :errors []}
                (map vector (map first pairs) parsed))))))

(defn- incremental-batch-puller
  [{:keys [dependency-entries] :as plan}]
  (let [cursor (atom (seq (get-in plan [:discovery :file-ns])))
        dependency-batch (atom (when (seq dependency-entries)
                                 {:entries dependency-entries :errors []}))
        fbs (max 1 (carto-config/file-batch-size))]
    (fn []
      (if-let [batch @dependency-batch]
        (do (reset! dependency-batch nil) batch)
        (pull-source-batch plan cursor fbs)))))

(defn- resolve-incremental-ids
  [{:keys [context discovery collectors]} all-ids]
  (let [external-qns (into #{}
                           (comp
                            (mapcat (fn [e]
                                      [(str (:callee-ns e) "/" (:callee-fn e))
                                       (str (:caller-ns e) "/" (:caller-fn e))]))
                            (remove #(contains? all-ids %)))
                           (concat (:call-graph discovery)
                                   (:cljel-call-graph collectors)))]
    (merge (kg-stage/timed* (:kg-stage context) :snippet-resolve
             #((get-in context [:ports :snippet-resolver-fn])
               external-qns (:project-id context)))
           all-ids)))

(defn- embed-incremental-batch
  [{:keys [context miss-counts]} entries]
  (let [{:keys [ports timings project-id kg-stage]} context]
    (kg-stage/timed* kg-stage :embed
      #(timed! timings :embed-ms
               (fn []
                 (let [ids (or ((:embed-fn ports) entries project-id) {})]
                   (when-let [counts (::dedupe/counts (meta ids))]
                     (swap! miss-counts (partial merge-with +) counts))
                   ids))))))

(defn- write-incremental-edges
  [{:keys [ports timings project-id kg-stage]} edge-seq]
  (kg-stage/timed* kg-stage :edge-write
    #(timed! timings :edges-ms
             (fn [] ((:edge-writer-fn ports) edge-seq project-id)))))

(defn- incremental-core-options
  [{:keys [context collectors n-batches] :as plan}]
  (merge collectors
         {:pull-batch-fn (incremental-batch-puller plan)
          :embed-fn (embedding-phase-fn
                     #(embed-incremental-batch plan %)
                     (fn [k forms]
                       (begin-embedding! (:project-id context) k n-batches forms))
                     #(set-phase! (:project-id context) :collect))
          :mem-check-fn (fn [prev]
                          (heap-pressure/check prev (carto-config/heap-watermarks)))
          :throttle-fn #(Thread/sleep 50)
          :write-edges-fn #(write-incremental-edges context %)
          :transactor-present-fn (or (get-in context [:ports :transactor-present-fn])
                                     (fn [] (some? (resolve-edge-transact))))
          :sleep-fn (fn [ms] (Thread/sleep (long ms)))
          :max-attempts edge-policy/default-max-attempts
          :backoff-ms edge-policy/default-backoff-ms
          :ids-xform-fn #(resolve-incremental-ids plan %)
          :n-batches n-batches}))

(defn- reconcile-incremental-edges
  [{:keys [context]} core-r]
  (let [{:keys [ports timings project-id scan-start kg-stage]} context]
    (kg-stage/timed* kg-stage :reconcile
      #(timed! timings :reconcile-ms
               (fn []
                 ((or (:reconcile-fn ports) result/reconcile!)
                  {:mode :files :project-id project-id :scan-start scan-start
                   :ids (vals (:all-ids core-r))
                   :legacy-aggregate-ids (:legacy-aggregate-ids core-r)
                   :legacy-aggregate-locations (:legacy-aggregate-locations core-r)
                   :aborted? (:aborted? core-r)
                   :write-ok? (edge-policy/reconcile-ok?
                               (:edge-write-outcome core-r))}))))))

(defn- incremental-scan-complete? [files core-r]
  (and (not (:aborted? core-r))
       (edge-policy/reconcile-ok? (:edge-write-outcome core-r))
       (empty? (:collect-errors core-r))
       (= (set files) (:certified-files core-r))))

(defn- reconcile-incremental-snippets
  [{:keys [context file-qns]} core-r reconcile-snippets?]
  (kg-stage/timed* (:kg-stage context) :snippet-reconcile
    (fn []
      (let [{:keys [ports project-id files deferred]} context
            keep (into {} (map (fn [f] [f (get @file-qns f #{})])) files)
            snippets (when (and reconcile-snippets?
                                (incremental-scan-complete? files core-r)
                                (not deferred))
                       ((or (:reconcile-file-snippets-fn ports)
                            reconcile/retract-file-snippets!) project-id keep))
            removed-ids (vec (:retracted-ids snippets))]
        {:file-qns keep :snippets snippets :removed-ids removed-ids
         :incident (when (seq removed-ids)
                     ((or (:retract-node-edges-fn ports)
                          reconcile-edges/retract-node-edges!) project-id removed-ids))}))))

(defn- certified-incremental-files
  [{:keys [context]} core-r reconcile-snippets?
   {:keys [snippets removed-ids incident]}]
  (let [{:keys [deferred]} context
        complete? (incremental-scan-complete? (:files context) core-r)]
    (cond
      deferred #{}
      (or (not reconcile-snippets?)
          (and complete? (map? snippets) (not (:reason snippets))
               (or (empty? removed-ids)
                   (and (map? incident) (not (:reason incident))))))
      (:certified-files core-r)
      :else #{})))

(defn- incremental-index-reconcile-failed?
  [{:keys [context]} core-r {:keys [snippets removed-ids incident]}]
  (let [{:keys [files deferred]} context]
    (and (incremental-scan-complete? files core-r) (not deferred)
         (or (not (map? snippets)) (:reason snippets)
             (and (seq removed-ids)
                  (or (not (map? incident)) (:reason incident)))))))

(defn- incremental-scan-response
  [plan core-r reconciled reconcile-snippets? snippet-state]
  (let [{:keys [context discovery miss-counts]} plan
        {:keys [deferred files]} context
        {:keys [by-file missed-fns fs-walked-fns edn-fns call-graph]} discovery
        {:keys [all-ids edge-count collected-edges]} core-r
        diag (result/assemble-diagnostics
              {:kind :rescan :files (count by-file) :forms (count all-ids)
               :edges edge-count :collected-edges collected-edges
               :call-graph-input-size (count call-graph)
               :core-r core-r :split-cljel? false})
        snippets (:snippets snippet-state)]
    (cond->
     (merge (result/assemble core-r diag reconciled)
            {:updated-files (+ (count by-file) (count missed-fns)
                               (count fs-walked-fns) (count edn-fns))
             :certified-files (certified-incremental-files
                               plan core-r reconcile-snippets? snippet-state)
             :snippets-reconciled (:retracted snippets)
             :inserted (:inserted @miss-counts)
             :updated (:updated @miss-counts)
             :retracted (long (or (:retracted snippets) 0))
             :file-qns (:file-qns snippet-state)
             :index-reconcile-failed?
             (incremental-index-reconcile-failed? plan core-r snippet-state)
             :collect-errors (vec (:collect-errors core-r))})
      deferred (assoc :lsp-deferred deferred))))

(defn- run-incremental-scan!
  "Run the prepared incremental pipeline and its persistence boundary."
  [context discovery reconcile-snippets?]
  (let [plan (prepare-incremental-pipeline context discovery)
        core-r (scan-project-core* (incremental-core-options plan))
        reconciled (reconcile-incremental-edges plan core-r)
        snippet-state (reconcile-incremental-snippets
                       plan core-r reconcile-snippets?)]
    (incremental-scan-response
     plan core-r reconciled reconcile-snippets? snippet-state)))

(defn- successful-incremental-scan! [context reconcile-snippets?]
  (let [t-nodes (System/nanoTime)
        discovery (kg-stage/timed* (:kg-stage context) :discovery
                    #(discover-incremental-files context))]
    (swap! (:timings context) assoc :nodes-ms
           (quot (- (System/nanoTime) t-nodes) 1000000))
    (run-incremental-scan! context discovery reconcile-snippets?)))

(defn- incremental-scan-pass
  "One `scan-files!` pass whose sub-stages note into the pass accumulator ACC.
   The pass never walks the workspace project tree (`scope-roots`): a scope
   that does not resolve falls through to its declared fallback and the
   answer carries a warning naming this pass's own misses. A pass whose files
   all hash to their projection checkpoint, under the same projection stamp,
   is cut off before analysis (`scan.cutoff`) unless the request says
   :force? true."
  [{:keys [reconcile-snippets?] :as request} acc]
  (scope-roots/in-kg-pass*
   (fn [misses]
     (let [context (incremental-scan-context (assoc request :kg-stage acc))
           report  (or (scan-cutoff/skipped-response context)
                       (analysis-error-response context)
                       (successful-incremental-scan! context reconcile-snippets?))]
       (scope-prep/note-tree-misses
        (finish-incremental-scan
         context
         (scan-cutoff/settle! context (projection-stamp (:project-dir context)) report))
        (misses))))))

(defn scan-files!
  "Incremental scan: re-scan specified files — snippet memories + KG edges.
   Does NOT update hashes — caller is responsible for that.
   Batch-optimized: single GPU embedding call + single KG transact!.

   Phase 3 also runs the M1.1 macroexpand-1 overlay over the rescanned
   file-ns map so hot-paths through DSL macros (defhandler, deftrifecta,
   defprop-*, integrant) regain edges that the AST pass cannot see.

   cljel files among `files` gain the SAME graded :cljel-static call +
   implements edges a full scan produces: the .cljel members are discovered,
   collected as nodes via the outline provider, and folded through the shared
   collectors/build-collectors. .edn files among `files` (clojure-lsp never
   surfaces them) are handled directly — filtered from `files`, hard-skipping
   .lsp/config.edn and honoring :carto :ignore + the byte cap (matching
   full-scan discovery so a node can't flip-flop between incremental and full
   scans) — and given nodes + :contains/:depends-on edges via :collect-edn-fn.
   A git-ignored .edn named EXPLICITLY by the caller is still rescanned (honor
   caller intent; the next full scan's reconcile is the backstop).

   .clj/.cljc/.cljs files named in `files` but ABSENT from LSP var-defs (a
   cache-lagged sidecar drops fresh files) are still discovered via the
   off-disk outline path: nodes index now; their call edges arrive once the
   sidecar catches up.

   The edge phase retries a transient 0-commit (bounded, per scan.edge-policy)
   and, if it still fails, SKIPS the per-file reconcile sweep (no-nuke) and
   returns a hard error so the scope is marked dirty rather than clean.

   CARTO-SCAN-LATENCY:
   - The outline parse of each file batch runs over a bounded pool
     (`scan.parallel/bounded-pmap`, :collect-parallelism port, default
     cores-1), order-preserving, a per-file failure kept per file.
   - The answer carries :timings {:analysis-ms :kondo-ms :lsp-wait-ms
     :nodes-ms :parse-ms :embed-ms :edges-ms :reconcile-ms :total-ms}, the
     Clojure twin of the polyglot report's per-leg breakdown.
   - An analysis tagged :lsp-deferred (the sidecar dump did not arrive
     inside the incremental timebox) indexes nodes but certifies NO file, so
     the caller keeps the old hash rows and the next sync fills the edges.

   Each pass records its sub-stages once as `[:carto/kg-stage stage]` rows.

   Input:  {:scope str, :files [str], :ports map?}
   Optional ports: :scope-resolver-fn (scope -> {:project-id :project-dir}),
   :file-probe (IFileProbe), :source-path-sync (ISourcePathSync),
   :dependency-entries-fn (no :sync-carto-roots-fn: scan writes no tracked
   .hive-project.edn roots, see the note above scan's seams),
   :register-grammars-fn, :transactor-present-fn, :reconcile-fn
   (options -> retracted edge count), :collectors-fn (collector deps -> closures),
   :collect-parallelism (long).
   Output: {:snippets N :edges N :updated-files N :errors [str] :warnings [str]
            :timings {...} :lsp-deferred kw?}"
  [request]
  (kg-stage/with-pass* :scan-files #(incremental-scan-pass request %)))

;; Forwarding shims to scan.tags (entry-file-path + entry-sha are public —
;; consumed by cartography.query + the query/perfile-hash tests). The per-file
;; hash tag codecs (carto/hash/file:/sha: + build-path->entry) moved with
;; store-hashes!* to scan.hashes.
(def entry-file-path #'tags/entry-file-path)
(def entry-sha #'tags/entry-sha)

;; Public re-export: store-hashes!* impl lives in scan.hashes — resolved by FQN
;; in perfile-hash / query-added / query-stale-disk tests.
(def store-hashes!* #'hashes/store-hashes!*)

;; Forwarding shims to scan.paths (resolve internal make-path-remapper refs).
(def ^:private file-uri->path #'paths/file-uri->path)
;; Forwarding shims to scan.diagnostics (silent-* are public re-exports).
(def silent-failure-error #'diagnostics/silent-failure-error)
(def silent-edges-warning #'diagnostics/silent-edges-warning)
(def ^:private merge-parser-reply #'diagnostics/merge-parser-reply)
(def ^:private merge-collected-file #'diagnostics/merge-collected-file)
;; Forwarding shim to scan.edge (collect-call-edges: used by scan-project-core*
;; edge closures + resolved by scan-edges-trifecta-test). kg-edge-chunk-size /
;; ->kg-edge-tx moved with the edge-writer pipeline — no scan.clj refs remain.
(def ^:private collect-call-edges #'edge/collect-call-edges)

(def ^:private collect-edn-edges
  "Facade shim: pure EDN containment + config->code ref edge collector. Kept
   private + at [edn-trees name->id] arity for scan-project!/scan-files!'s
   :collect-edn-fn closures. Impl: scan.edge/collect-edn-edges."
  #'edge/collect-edn-edges)

;; Forwarding shim to scan.dedupe (public re-export of the testable core).
(def batch-add-memory-entries-core* #'dedupe/batch-add-memory-entries-core*)

(defn- edge-phase-done-phase
  "Terminal progress phase for an edge-write outcome: :edges-failed when the
   write failed outright, :edges-partial when it was INCOMPLETE (some chunks
   dropped), else :done. Progress is display-only — the durable readiness
   authority is finalize-scope! keying off :errors."
  [outcome]
  (cond
    (edge-policy/failed? outcome) :edges-failed
    (edge-policy/dirty? outcome)  :edges-partial
    :else                         :done))
