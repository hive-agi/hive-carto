;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.ports
  "L1 ISP ports for the scan pipeline — narrow protocol seams the L3+ pipelines
   depend on (DIP), with concrete record adapters supplied by the composition
   root (scan.adapters). Pure declarations: no state, no IO, no requires.

   The full SOLID design targets 12 ports (IEntryIndexer, ISnippetStore,
   IEdgeTransactor, IEventSink, IScopeResolver, IOutlineProvider,
   IProtoGraphSource, ILocationResolver, ISourcePathSync, ISentinelStore,
   IProgressSink, IFileProbe). Each is authored HERE at the step its adapter is
   wired (steps 16-22), co-designed with its method signature — rather than
   front-loading 11 implementor-less protocols with unpinned signatures.
   IEdgeTransactor lands first (relocated from scan.edge-writer, step 12) because
   it already has a live implementor (SlotEdgeTransactor) + consumer.
   IOutlineProvider lands second (step 16, with scan.collect as its consumer).")

(defprotocol IEdgeTransactor
  "ISP port: commit ONE pre-projected chunk of :kg-edge/* entity-maps.
   Narrow by design — implementations own slot routing + sync semantics.
   Consumed by scan.edge-writer/write-edge-chunks!; implemented by
   scan.adapters/SlotEdgeTransactor (the :carto-slot Datalevin writer)."
  (-transact-edges! [this tx-data]
    "Transact `tx-data` (a vec of :kg-edge/* entity-maps) synchronously and
     return the tx-report (whose :tx-data datoms carry :added), or throw. A nil
     return / missing :added datoms are treated by the caller as zero committed."))

(defprotocol IOutlineProvider
  "ISP port: fetch the structural outline for ONE source file. Narrow by
   design — the adapter owns the LSP/structural bridge + error handling.
   Consumed by scan.collect/collect-file-entries; implemented by
   scan.adapters/StructuralOutlineProvider (wraps structural.core/outline)."
  (-outline [this file-path]
    "Return the structural outline map for `file-path` (carrying a :forms seq),
     or nil when the file can't be outlined (missing, parse error, bridge
     unavailable). Never throws — errors degrade to nil."))

(defprotocol IProtoGraphSource
  "ISP port: derive the protocol-implementation graph for a set of var-defs.
   Narrow by design — the adapter owns where the graph comes from. Consumed by
   scan.collect/collect-proto-edges; implemented by
   scan.adapters/SourceProtoGraphSource (reads the protocols each
   defrecord/deftype names, via scan.proto-source/proto-graph)."
  (-proto-graph [this var-defs]
    "Return the protocol-implementation graph map (carrying an :impls seq of
     {:impl-ns :impl-name :protocol-ns :protocol-name ...}) for `var-defs`, or
     nil when the bridge is unavailable. Never throws."))

(defprotocol IScopeResolver
  "ISP port: expand one carto project identity into the visible scope tags that
   must be persisted on emitted entries. Narrow by design — implementations own
   HCR lookup, canonicalization, and degraded fallback semantics. Consumed by
   scan.adapters/inject-scope-tags; implemented by scan.adapters/HcrScopeResolver."
  (-scope-tags [this project-id]
    "Return a non-empty set of scope tags for `project-id`, e.g.
     #{\"scope:project:hive-knowledge\" \"scope:project:hive\"}. Never throws;
     degraded implementations must at least return the self scope tag."))

(defprotocol ISourcePathSync
  "Port for pre-scan source-path synchronization."
  (-sync-source-paths! [this project-id project-dir]
    "Return a sync result map. Never throws."))

(defprotocol IProgressSink
  "ISP port: write and read live scan progress for one project."
  (-reset-progress! [this project-id files-total])
  (-mark-queued! [this project-id position total])
  (-set-phase! [this project-id phase])
  (-mark-throttled! [this project-id heap-pct wait-max-ms])
  (-tick-files-seen! [this project-id])
  (-progress [this project-id])
  (-mark-started! [this project-id]
    "A worker claimed the scan; no pipeline phase reported yet (:starting).")
  (-begin-embedding! [this project-id batch batches forms]
    "Enter :embedding for file-batch `batch` of `batches`, `forms` forms.")
  (-plan-chunks! [this project-id n]
    "Add `n` planned embed chunks to the chunk total.")
  (-tick-chunk! [this project-id entries]
    "One embed chunk of `entries` forms was indexed."))

(defprotocol ILocationResolver
  "ISP port: resolve host filesystem locations for the scan pipeline. Narrow by
   design -- the adapter owns HCR project-tree lookup, absolute-path
   shortcutting, HIVE_ROOT conventions, and the lsp-mcp sidecar bridge. Consumed
   by scan.remap/make-path-remapper; implemented by
   scan.adapters/DiskLocationResolver."
  (-project-dir [this project-id]
    "Return the absolute directory String for `project-id`, or nil. Resolution
     order: HCR project tree, then a literal absolute-path shortcut, then
     HIVE_ROOT/<project-id> (and the -gitea suffix).")
  (-workspace-root [this]
    "Return the host directory the LSP sidecar mounts as `/workspace`, or nil."))

(defprotocol IFileProbe
  "ISP port: read-only host filesystem probes for the scan pipeline. Narrow by
   design -- the adapter owns java.io.File access and the source-root discovery
   bridge. Consumed by scan.remap/make-path-remapper and the scan facade's
   files=0 diagnostic; implemented by scan.adapters/FsProbe."
  (-exists? [this path]
    "Return true when `path` names an existing file or directory on disk. nil
     path returns false.")
  (-project-has-clj-sources? [this project-dir]
    "Return true when `project-dir` contains any .clj/.cljc/.cljs under its
     deps.edn source roots (default src/test). Never throws.")
  (-list-source-files [this project-dir exts]
    "Return a vector of absolute paths under `project-dir`'s deps.edn source
     roots (default src/test) whose filename ends in any extension string in
     `exts` (e.g. #{\".cljel\"}). Recursive; distinct; empty on error. Never
     throws.")
  (-list-edn-files [this project-dir]
    "Return a vector of absolute paths of every indexable .edn under
     `project-dir`: whole tree minus hard prunes (.git/target/.cpcache/
     node_modules) + symlinked dirs, minus files above the carto edn byte cap,
     minus the VENDORED edn paths (config/vendored-edn? — **/.lsp/config.edn
     and **/.clj-kondo/imports/**, which clj-kondo regenerates and nobody
     edits), minus git-ignored + .hive-project.edn :carto :ignore paths
     (best-effort, degrades open). Distinct. Never throws; [] on error."))

(defprotocol IEventSink
  "ISP port: best-effort fire-and-forget broadcast of one scan-pipeline event.
   Narrow by design — the adapter owns the hive-events dispatch bridge and the
   sync/async choice. Consumed by scan.dedupe (dedupe-stats) + scan.hashes
   (hash-updated) via composition-root method-refs; implemented by
   scan.adapters/HiveEventSink."
  (-emit! [this event-type data]
    "Broadcast `[event-type data]` best-effort. Never throws; a missing bridge
     is a silent no-op (events are observational, must never break writes)."))

(defprotocol ISnippetStore
  "ISP port: read/write the carto snippet slot for the scan pipeline. Narrow by
   design — the adapter owns the vectordb-facade requiring-resolve bridge, scope
   canonicalisation, and canonical-id upserts. Consumed by scan.hashes/store-hashes!*
   (via composition-root method-refs) and the dedupe find-existing lookup;
   implemented by scan.adapters/VectordbSnippetStore."
  (-find-existing [this id]
    "Return the snippet entry at canonical `id`, or nil (bridge unavailable /
     absent). Never throws.")
  (-query-by-tags [this tags]
    "Return the seq of entries carrying ALL `tags` in the store's project scope,
     or [] on miss. Never throws.")
  (-index-entry! [this entry]
    "Upsert `entry` (scope tags injected, project scope stamped) and return its
     entry-id.")
  (-delete-entry! [this id]
    "Delete the entry at `id`."))

(defprotocol IEntryIndexer
  "ISP port: batch-embed + upsert ONE chunk of collected snippet entries. Narrow
   by design — the adapter owns the vectordb-facade batch bridge + GPU-safe error
   rescue. Consumed by scan.dedupe/batch-add-memory-entries-core* (via a
   composition-root method-ref); implemented by scan.adapters/VectordbEntryIndexer."
  (-index-chunk! [this chunk]
    "Batch-embed + upsert `chunk` (a vec of entry maps). Best-effort: rescues to
     nil on failure so a bad chunk never aborts the scan."))

(defprotocol ISentinelStore
  "ISP port: resolve the active :carto backend identity for sentinel pinning.
   Narrow by design — the adapter owns the hive-mcp.protocols.memory registry
   requiring-resolve bridge + store-status/backend-key/class coercion. Consumed
   by scan.sentinel-pin/pin-sentinel-if-needed!; implemented by
   scan.adapters/RegistrySentinelBackend."
  (-active-backend [this]
    "Return the active :carto backend as a keyword, or nil when no :carto store
     is registered. Never throws."))

(defprotocol ICljelAnalysisSource
  "ISP port: statically analyze a set of .cljel files into the LSP-shaped
   call-graph + proto-graph the shared scan collectors consume. Narrow by
   design — the adapter owns the clojure-elisp analyzer bridge (lazy
   requiring-resolve), the elisp reader repair, and resilient per-form recovery.
   Consumed by the scan facade's :collect-call-fn/:collect-proto-fn closures;
   implemented by scan.adapters/CljelAnalysisSource."
  (-analyze-cljel [this file->ns]
    "Given `file->ns` (a map of absolute .cljel path -> namespace string, the
     same map scan hands the parser pool), return
       {:call-graph  [{:caller-ns :caller-fn :callee-ns :callee-fn} ...]
        :proto-graph {:impls [{:impl-ns :impl-name :protocol-ns :protocol-name} ...]}}
     — the SAME shapes the clojure-lsp call-graph and IProtoGraphSource produce,
     so both drop into edge/collect-call-edges + collect/collect-proto-edges
     unchanged (Liskov). Never throws; a missing clojure-elisp lib, an unreadable
     file, or an unparseable form degrades to empty graphs / skipped forms."))