;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.adapters
  "L6 composition root for the scan pipeline: the concrete, impure edge —
   lazy symbol resolution + record adapters that implement the L1 ports.

   This is deliberately the ONE place `requiring-resolve` and `defrecord` live,
   so the L3+ pipelines (scan.edge-writer, scan.loop, scan.dedupe, scan.hashes)
   stay pure and depend only on injected ports/closures (DIP). Contents:

     - resolve-fn            — the requiring-resolve primitive every bridge uses.
     - compute/inject-scope-tags — HCR scope-tag expansion (gains an
                               IScopeResolver port @ step 18).
     - SlotEdgeTransactor    — ports/IEdgeTransactor adapter over the :carto-slot
                               Datalevin writer.
     - resolve-edge-transact — builds the transactor, or nil when the bridge is
                               absent.
     - get-outline           — the hive-carto.structural/outline bridge.
     - StructuralOutlineProvider — ports/IOutlineProvider adapter over it
                               (consumed by scan.collect).

   Depends only downward: scan.ports (L1) for the port it implements, the
   config/result floor (carto-config, hive-dsl.result), and entry-query — the
   ONE tag-query leaf, so the snippet store fans out over a scope bucket
   through the same implementation every other carto reader uses. The scan
   facade (L7) re-exports the private surface via `def` shims so frozen FQNs
   stay bound."
  (:require [clojure.string :as str]
            [hive-carto.cartography.config :as carto-config]
            [hive-carto.cartography.scan.ports :as ports]
            [hive-carto.cartography.entry-query :as eq]
            [hive-dsl.result :as r]
            [hive-carto.cartography.scan.progress :as progress]
            [hive-carto.cartography.scan.cljel-analysis :as ca]
            [clojure.java.shell :as shell]
            [hive-spi.log.ports :as log]
            [hive-carto.cartography.source-paths :as source-paths]
            [hive-carto.structural :as structural]
            [hive-carto.cartography.scan.proto-source :as proto-source]
            [hive-carto.cartography.slots :as slots]
            [hive-carto.cartography.scan.analysis :as analysis]
            [hive-weave.parallel :as wp]
            [malli.core :as m]))

;; =============================================================================
;; Symbol Resolution (lazy — no compile-time coupling)
;; =============================================================================

(defn resolve-fn
  "Resolve a symbol via requiring-resolve. Returns the var's fn or nil."
  [sym]
  (r/rescue nil (requiring-resolve sym)))

(defn sidecar-degradation
  "Best-effort classpath warning from the sidecar cache for `project-dir`.
   Only a fresh, OK generation with a degradation reason contributes evidence.
   The metadata reader is optional: carto must also scan without lsp-mcp loaded.
   A read failure is unknown, never proof of a complete classpath."
  [project-dir]
  (r/rescue nil
    (when-let [project-id-for (resolve-fn 'lsp-mcp.cache/project-id-for)]
      (when-let [read-meta (resolve-fn 'lsp-mcp.cache/read-meta)]
        (when-let [read-analysis (resolve-fn 'lsp-mcp.cache/read-analysis)]
          (when-let [project-id (project-id-for project-dir)]
            (let [meta (read-meta project-id)]
              (when (and (= :ok (:status meta))
                         (:degraded meta)
                         (read-analysis project-id {:source-root project-dir}))
                {:degraded (:degraded meta)
                 :log-path (str (if-let [cache-dir (resolve-fn 'lsp-mcp.cache/cache-dir)]
                                  (cache-dir)
                                  (str (System/getProperty "user.home") "/.cache/hive-lsp"))
                                "/" project-id "/dump.classpath.log")
                 :warning (str "Sidecar analysis of " project-id " is degraded ("
                               (name (:degraded meta))
                               "): project sources only, dependency definitions missing.")}))))))))

(defn sidecar-fresh?
  "True when the lsp sidecar cache holds a generation that
   `lsp-mcp.cache/read-analysis` would serve for `project-dir`: meta status
   :ok and no source file or directory under the root newer than the dump.
   The same two checks read-analysis makes, without parsing the dump. False
   when lsp-mcp is not loaded, the project is outside the sidecar workspace,
   or any read fails: the full scan then answers from kondo instead of
   waiting on a sidecar job (CARTO-SCAN-PERF)."
  [project-dir]
  (boolean
   (r/rescue false
     (when-let [project-id-for (resolve-fn 'lsp-mcp.cache/project-id-for)]
       (when-let [read-meta (resolve-fn 'lsp-mcp.cache/read-meta)]
         (when-let [newer? (resolve-fn 'lsp-mcp.cache/source-tree-newer-than?)]
           (when-let [project-id (project-id-for project-dir)]
             (let [meta (read-meta project-id)]
               (and (= :ok (:status meta))
                    (number? (:timestamp meta))
                    (not (newer? project-dir (* 1000 (long (:timestamp meta))))))))))))))

(defn warm-sidecar!
  "Queue a sidecar dump for `project-dir` on a background future and return
   at once. `lsp-mcp.sidecar/request-analysis!` coalesces onto a job already
   queued or running, so repeated scans add no work. A kondo-primary full
   scan calls this so the NEXT scan can find a fresh generation. nil when
   lsp-mcp is not loaded or the project is outside the sidecar workspace."
  [project-dir]
  (r/rescue nil
    (when-let [project-id-for (resolve-fn 'lsp-mcp.cache/project-id-for)]
      (when-let [request! (resolve-fn 'lsp-mcp.sidecar/request-analysis!)]
        (when-let [project-id (project-id-for project-dir)]
          (future (r/rescue nil (request! project-id))))))))

(defn gated-lsp-data
  "Production full-scan :lsp-data-fn. `analysis/resolve-analysis` over the
   sidecar freshness probe, the time-boxed LSP resolve (or `lsp-fn`, the scan
   facade's seam) and the background warm-up. CARTO_KONDO_PRIMARY=off
   restores the unconditional LSP wait.
   params: {:project-root str :kondo-prefetch handle?}."
  ([params] (gated-lsp-data analysis/resolve-lsp-data-timeboxed params))
  ([lsp-fn params]
   (analysis/resolve-analysis
    {:fresh-fn sidecar-fresh?
     :lsp-fn   lsp-fn
     :warm-fn  warm-sidecar!
     :enabled? (analysis/kondo-primary-enabled? (System/getenv "CARTO_KONDO_PRIMARY"))}
    params)))

;; =============================================================================
;; Scope-tag expansion (HCR walk) — IScopeResolver port lands @ step 18
;; =============================================================================

(declare resolve-scope-resolver)

(defn compute-scope-tags
  "Compute the full visible scope-tag set for `project-id` (self +
   ancestors via HCR walk). Public for compatibility; delegates to the
   `IScopeResolver` port so HCR lookup stays behind the adapter boundary."
  [project-id]
  (ports/-scope-tags (resolve-scope-resolver) project-id))

(defn inject-scope-tags
  "Inject project + ancestor scope tags via an `IScopeResolver`.

   Two-arity form keeps the historical scan facade contract. Three-arity form
   exposes the protocol seam for tests and pure consumers. Existing `scope:`
   tags remain caller-owned and are never expanded."
  ([tags project-id]
   (inject-scope-tags (resolve-scope-resolver) tags project-id))
  ([scope-resolver tags project-id]
   (let [tagvec (vec tags)]
     (if (some #(and (string? %) (str/starts-with? % "scope:")) tagvec)
       tagvec
       (let [scope-tags (ports/-scope-tags scope-resolver project-id)
             present?   (set tagvec)]
         (into tagvec (remove present?) scope-tags))))))

;; =============================================================================
;; Carto-facade vectordb bridges — ISnippetStore / IEntryIndexer / IEventSink
;; adapters over the vectordb-facade + hive-events requiring-resolve bridges.
;; Relocated from the scan facade @ step 13 so ALL requiring-resolve wiring lives
;; in this L6 composition root. The pure cores (scan.dedupe / scan.hashes) stay
;; effect-free and consume the port method-refs the resolve-* builders hand them.
;; =============================================================================

(defrecord HiveEventSink [dispatch-sym]
  ports/IEventSink
  (-emit! [_ event-type data]
    (when-let [d (resolve-fn dispatch-sym)]
      (r/rescue nil (d [event-type data])))))

(defn- emit-hash-updated!
  "Named :emit! sink for the hash-store pipeline — fire a best-effort
   :carto/hash-updated event through `sink` (an IEventSink). Kept as the frozen
   [file-path sha] arity that scan.hashes/store-hashes!* calls as (emit! fp sha)."
  [sink file-path sha]
  (ports/-emit! sink :carto/hash-updated {:file file-path :hash sha}))

(defn scope-bucket
  "Every project-id spelling `project-id`'s rows may be indexed under, via the
   ONE definition in `carto-editing.bridges/scope-bucket` (late-bound, as every
   cross-module reach in this composition root is). `[project-id]` when that
   bridge is unavailable — the pre-bucket behaviour, never fewer spellings.

   A snippet answers only to the spelling it was indexed under, so an
   enumeration keyed on one spelling under-reports the store: the reap
   universe (`scan/indexed-files`, `scan.hashes/store-hashes!*`) would then be
   NARROWER than the read universe every query fans out over, and rows the
   reader still serves are invisible to the reaper."
  [project-id]
  (or (r/rescue nil
        (when-let [f (resolve-fn 'hive-carto.carto-editing.bridges/scope-bucket)]
          (seq (f project-id))))
      [project-id]))

(defrecord VectordbSnippetStore [get-entry-fn query-fn index-fn delete-fn project-id]
  ports/ISnippetStore
  (-find-existing [_ id]
    (when get-entry-fn (r/rescue nil (get-entry-fn id))))
  (-query-by-tags [_ tags]
    (eq/query-entries (vec tags)
                      {:scopes   (scope-bucket project-id)
                       :limit    10000
                       :on-error :empty
                       :query-fn query-fn}))
  (-index-entry! [_ entry]
    (let [tags (inject-scope-tags (:tags entry) project-id)]
      (index-fn (assoc entry
                       :tags       (vec tags)
                       :project-id project-id))))
  (-delete-entry! [_ id]
    (delete-fn id)))

(defrecord VectordbEntryIndexer [index-fn]
  ports/IEntryIndexer
  (-index-chunk! [_ chunk]
    ;; A chunk whose whole batch call threw against a PRESENT store landed
    ;; nothing: answer one nil per entry so scan.dedupe counts every entry
    ;; dropped (and retries it) instead of reading a bare nil as "no evidence".
    ;;
    ;; An ABSENT store (no :carto slot registered) is not a dropped upsert:
    ;; there is no snippet index to go stale, only the degraded env that
    ;; catchup readiness already reports as :store-unavailable. The canonical
    ;; ids still key the KG edges this scan writes, so it stays "no evidence"
    ;; (nil), as before. Counting it dropped would empty every rescan in a
    ;; store-less JVM into a silent 0-forms failure.
    (try
      (index-fn chunk)
      (catch Exception e
        (if (= :carto/store-unavailable (:error (ex-data e)))
          nil
          (do (log/warn "carto entry indexer: batch upsert threw:" (ex-message e))
              (vec (repeat (count chunk) nil))))))))

(defn resolve-snippet-store
  "Build the write-capable `ISnippetStore` over the carto vectordb-facade slot,
   or nil when the query/index/delete bridges are unavailable (degraded env).
   get-entry-by-id is optional — `-find-existing` degrades to nil without it."
  [project-id]
  (let [get-fn    (resolve-fn 'hive-carto.cartography.vectordb-facade/get-entry-by-id)
        query-fn  (resolve-fn 'hive-carto.cartography.vectordb-facade/query-entries)
        index-fn  (resolve-fn 'hive-carto.cartography.vectordb-facade/index-memory-entry!)
        delete-fn (resolve-fn 'hive-carto.cartography.vectordb-facade/delete-entry!)]
    (when (and query-fn index-fn delete-fn)
      (->VectordbSnippetStore get-fn query-fn index-fn delete-fn project-id))))

(defn resolve-entry-indexer
  "Build the `IEntryIndexer` over the vectordb-facade batch bridge, or nil when
   the batch index bridge is unavailable (degraded env)."
  []
  (when-let [index-fn (resolve-fn 'hive-carto.cartography.vectordb-facade/index-memory-entries!)]
    (->VectordbEntryIndexer index-fn)))

(defn resolve-find-existing-fn
  "Return the `(fn [id] -> entry | nil)` the dedupe core injects as
   :find-existing-fn — a method-ref onto `-find-existing` of a read-only
   VectordbSnippetStore. Degrades to nil-returning when get-entry-by-id is absent."
  []
  (partial ports/-find-existing
           (->VectordbSnippetStore
             (resolve-fn 'hive-carto.cartography.vectordb-facade/get-entry-by-id)
             nil nil nil nil)))

(defn resolve-find-existing-batch-fn
  "Resolve the `(fn [ids] -> [entry])` batch read of the rows at `ids`
   (vectordb-facade/get-entries-by-ids), or nil when the facade is absent."
  []
  (resolve-fn 'hive-carto.cartography.vectordb-facade/get-entries-by-ids))

(def ^:private position-write-concurrency
  "Metadata writes in flight at once for one batch."
  12)

(defn resolve-position-writer
  "Resolve the `(fn [[{:id :project-id :tags}]] -> [result-or-nil])` that
   writes each row's tags without re-embedding
   (vectordb-facade/update-metadata!), positional, or nil when the facade is
   absent. A write that re-embeds, fails or times out answers nil, so the
   caller indexes that form in full instead."
  []
  (when-let [update! (resolve-fn 'hive-carto.cartography.vectordb-facade/update-metadata!)]
    (fn [updates]
      (vec (wp/bounded-pmap
            {:concurrency position-write-concurrency :timeout-ms 30000 :fallback nil}
            (bound-fn [{:keys [id project-id tags]}]
              (r/rescue nil
                (let [res (update! id {:project-id project-id :tags tags})]
                  (when (and (= :metadata (:mode res)) (some? (:entry res)))
                    id))))
            updates)))))

(defn resolve-emit-fn
  "Return the `(fn [event-type data])` the dedupe core injects as :emit-fn —
   a method-ref onto `-emit!` of a synchronous HiveEventSink."
  []
  (partial ports/-emit! (->HiveEventSink 'hive.events/dispatch-sync)))

(defn resolve-store
  "Resolve the carto snippet slot into the store map that
   scan.hashes/store-hashes!* consumes, {:query :add! :delete! :emit!}, where
   every value is a NAMED method-ref onto a VectordbSnippetStore plus an async
   HiveEventSink. Returns nil when the write bridges are unavailable (degraded env).

   Also carries :delete-many!, the facade's `delete-entries!`, when it
   resolves, so a sweep deletes all its ids in one call instead of one call
   per row (see `delete-batch/delete-all!`).

   The sink dispatches through 'hive.events/dispatch, which is asynchronous and
   owns the registry the host also dispatches through. It previously named
   the host's events.core dispatch-async, a var that has never existed, so
   HiveEventSink's own `when-let` bound nil and :carto/hash-updated was never
   emitted from this path."
  [project-id]
  (when-let [store (resolve-snippet-store project-id)]
    (let [sink        (->HiveEventSink 'hive.events/dispatch)
          delete-many (resolve-fn 'hive-carto.cartography.vectordb-facade/delete-entries!)]
      (cond-> {:query   (partial ports/-query-by-tags store)
               :add!    (partial ports/-index-entry! store)
               :delete! (partial ports/-delete-entry! store)
               :emit!   (partial emit-hash-updated! sink)}
        delete-many (assoc :delete-many! delete-many)))))

;; =============================================================================
;; KG Edge transactor adapter — ports/IEdgeTransactor over the :carto slot.
;; =============================================================================

(defrecord SlotEdgeTransactor [transact-fn]
  ports/IEdgeTransactor
  (-transact-edges! [_ tx-data]
    (transact-fn :carto tx-data)))

(defn resolve-edge-transact
  "Resolve the :carto-slot transact bridge as an `IEdgeTransactor`, or nil when
   no store provides it.

   Carto-derived edges live in the :carto slot (Datalevin per storage plan,
   an earlier design decision) — LMDB has no .ksv.new rename race
   that corrupted datahike+konserve under the 51-scope concurrent fan-out."
  []
  (when-let [transact-fn (slots/slot-fn :transact!)]
    (->SlotEdgeTransactor transact-fn)))

;; =============================================================================
;; Structural outline adapter — ports/IOutlineProvider over structural.core.
;; =============================================================================

(defn get-outline
  "Get structural outline for a file via the hive-carto.structural seam.
   Returns outline map or nil."
  [file-path]
  (r/rescue-log "get-outline" nil
                (let [result (structural/outline {:file file-path})]
                  (when (and result (not (:error result)))
                    result))))

(defrecord StructuralOutlineProvider [outline-fn]
  ports/IOutlineProvider
  (-outline [_ file-path]
    (outline-fn file-path)))

(defrecord SourceProtoGraphSource []
  ports/IProtoGraphSource
  (-proto-graph [_ var-defs]
    (proto-source/proto-graph var-defs)))

;; =============================================================================
;; cljel semantic-edge adapter — ports/ICljelAnalysisSource + a pre-computed
;; ports/IProtoGraphSource, both over the clojure-elisp analyzer bridge.
;;
;; clojure-lsp emits no .cljel var-defs/call-graph, so cljel forms index as
;; ISOLATED nodes (0 call/implements edges). This adapter derives the missing
;; edges from the AUTHORITATIVE clojure-elisp analyzer (the elisp compiler's own
;; front-end), reached by lazy requiring-resolve so hive-knowledge keeps zero
;; compile-time coupling to the elisp lib — absent lib => empty graphs, never a
;; broken scan.
;; =============================================================================

(def ^:private cljel-analyzer-syms
  "Fully-qualified clojure-elisp bridge symbols. `*env*` is BOUND (not called),
   so it must resolve to the Var itself.

   `:preprocess` lists candidates, newest home first. clojure-elisp moved
   preprocess-elisp-syntax from clojure-elisp.core to clojure-elisp.compile
   (commit cb58c1b, 2026-07-11, 'stratify compiler'); every release from
   0.7.2 on has it only in compile. Naming core alone made this bridge
   resolve to nil on a classpath that carries the analyzer, and with it every
   cljel call edge was gone."
  {:preprocess    ['clojure-elisp.compile/preprocess-elisp-syntax
                   'clojure-elisp.core/preprocess-elisp-syntax]
   :analyze       'clojure-elisp.analyzer/analyze
   :build-ns-env  'clojure-elisp.analyzer/build-ns-env
   :pre-scan-defs 'clojure-elisp.analyzer/pre-scan-defs
   :qualify       'clojure-elisp.emitter/ns-qualify-name
   :env-var       'clojure-elisp.analyzer/*env*})

(defn- resolve-cljel-analyzer
  "Resolve the clojure-elisp analyzer bridge to a map of callables + the `*env*`
   Var, or nil when the lib is not on the classpath (degraded env: cljel edges
   are simply skipped). `:preprocess` resolves to its first candidate found."
  []
  (let [{:keys [preprocess analyze build-ns-env pre-scan-defs qualify env-var]} cljel-analyzer-syms
        pre (some resolve-fn preprocess)
        anz (resolve-fn analyze)
        bne (resolve-fn build-ns-env)
        psd (resolve-fn pre-scan-defs)
        qlf (resolve-fn qualify)
        env (r/rescue nil (requiring-resolve env-var))]
    (when (and pre anz bne psd qlf env)
      {:preprocess pre :analyze anz :build-ns-env bne :pre-scan-defs psd :qualify qlf :env-var env})))

(defn analyzer-available?
  "True when the clojure-elisp analyzer bridge resolves on the classpath."
  []
  (boolean (resolve-cljel-analyzer)))

(defn- read-cljel-forms
  "Read raw .cljel `src` into a vec of forms via clojure-elisp's OWN reader
   recipe (preprocess-elisp-syntax + bracket-wrapped read-string), so elisp-only
   tokens (1+/1-/?/) read cleanly instead of throwing. [] on read error."
  [ce src]
  (r/rescue [] (read-string (str "[" ((:preprocess ce) src) "]"))))

(defn- analyze-forms-resiliently
  "Analyze `forms` with `env-map` bound into the analyzer's `*env*`, recovering
   PER FORM: a form the analyzer can't handle (elisp-macro coverage gaps make
   ~half of real files throw at WHOLE-FILE granularity otherwise) is dropped, not
   fatal. Returns the vec of successfully-analyzed AST nodes."
  [ce env-map forms]
  (with-bindings {(:env-var ce) env-map}
    (into [] (keep #(r/rescue nil ((:analyze ce) %)) forms))))

(defn- analyze-cljel-file
  "Analyze ONE cljel file's `src`, seeding namespace context from a leading
   `(ns ...)` when present, else from `ns-str` (the scan-assigned
   pseudo-namespace) so ns-less runtime sources still resolve intra-file. The
   pre-scanned defs are ALSO aliased under their runtime elisp names
   (cljel-analysis/mangled-def-aliases) so mangled sibling calls resolve to this
   ns. Variables (defvar, defcustom, ...) join the analyzer's :defs as values,
   which the analyzer's own pre-scan leaves out, so a defn reading or setting
   one resolves to this ns; `:values` carries them under their literal names
   for the batch extern. Returns {:asts [ast ...] :demangle {mangled-sym
   short-sym} :ns-sym sym :defs {short-sym def-info} :values {sym {:ns :name}}}.
   `ns-str` is the SAME name scan indexed the file under (cljel-file->ns),
   keeping emitted qns consistent with the node index."
  [ce ns-str src]
  (let [forms   (read-cljel-forms ce src)
        base    @(:env-var ce)
        has-ns? (and (seq forms) (seq? (first forms)) (= 'ns (first (first forms))))
        ns-sym  (if has-ns?
                  (:name ((:analyze ce) (first forms)))
                  (symbol ns-str))
        body    (if has-ns? (rest forms) forms)
        values  (ca/value-defs ns-sym body)
        defs    (merge (into {} (map (fn [[sym _]] [sym {:private? false :kind :def}])) values)
                       ((:pre-scan-defs ce) body))
        {:keys [defs-aliases demangle]} (ca/mangled-def-aliases (:qualify ce) ns-sym defs)
        defs'   (merge defs defs-aliases)]
    {:demangle demangle
     :ns-sym ns-sym
     :defs defs
     :values values
     :asts (if has-ns?
             (let [ns-ast ((:analyze ce) (first forms))
                   ns-env ((:build-ns-env ce) (:requires ns-ast))]
               (into [ns-ast]
                     (analyze-forms-resiliently
                      ce (merge base {:ns ns-sym :defs defs'} ns-env) body)))
             (analyze-forms-resiliently
              ce (merge base {:ns ns-sym :defs defs'}) body))}))

(defn- cljel-path?
  "True for a .cljel source. The scan hands this adapter every fs-walked
   dialect (.cljr, .bb, .lpy, .cljrs, .cljw beside .cljel); only .cljel is
   ClojureElisp, and reading the others with the elisp analyzer would invent
   edges for them."
  [path]
  (str/ends-with? (str path) ".cljel"))

(defn- analyze-cljel-files
  "Analyze every .cljel `file->ns` (abs-path -> ns-string) entry, then project
   a merged {:call-graph [...] :impls [...]}. Callee names emitted under
   runtime elisp aliases demangle back to their short defs; a batch-level
   extern (mangled->qn map plus every file's variables under their literal
   names) resolves CROSS-file calls and variable references the per-file
   analyzer leaves unresolved. A name in neither (an elisp built-in such as
   `length` or `message`) stays unresolved and makes no edge. Best-effort per
   file."
  [ce file->ns]
  (let [analyzed (mapv (fn [[path ns-str]]
                         (r/rescue {:asts [] :demangle {} :ns-sym nil :defs {} :values {}}
                           (analyze-cljel-file ce ns-str (slurp path))))
                       (filter (comp cljel-path? key) file->ns))
        ns->defs (reduce (fn [m {:keys [ns-sym defs]}]
                           (if ns-sym (update m ns-sym merge defs) m))
                         {}
                         analyzed)
        extern   (merge (ca/mangled->qn-map (:qualify ce) ns->defs)
                        (apply merge (map :values analyzed)))]
    (reduce
     (fn [acc {:keys [asts demangle]}]
       (let [demangled #(get demangle % %)]
         (-> acc
             (update :call-graph into
                     (map (fn [e]
                            (ca/reverse-munge-callee
                             (:qualify ce) ns->defs
                             (update e :callee-fn demangled)))
                          (ca/ast->call-graph asts extern)))
             (update :impls into (:impls (ca/ast->proto-graph asts))))))
     {:call-graph [] :impls []}
     analyzed)))

(defrecord CljelAnalysisSource []
  ports/ICljelAnalysisSource
  (-analyze-cljel [_ file->ns]
    (if-let [ce (resolve-cljel-analyzer)]
      (r/rescue-log "carto/cljel-analysis" {:call-graph [] :proto-graph {:impls []}}
        (let [{:keys [call-graph impls]} (analyze-cljel-files ce file->ns)]
          {:call-graph call-graph :proto-graph {:impls impls}}))
      {:call-graph [] :proto-graph {:impls []}})))

(defrecord PreComputedProtoGraphSource [proto-graph]
  ports/IProtoGraphSource
  (-proto-graph [_ _var-defs] proto-graph))

(defn- fallback-scope-tags
  [project-id]
  (if (= project-id "global")
    #{"scope:global"}
    #{(str "scope:project:" project-id)}))

(defrecord HcrScopeResolver [visible-scope-tags-fn canonical-project-id-fn]
  ports/IScopeResolver
  (-scope-tags [_ project-id]
    (let [canonical ((or canonical-project-id-fn identity) project-id)]
      (or (when visible-scope-tags-fn
            (let [tags (r/guard Exception nil
                                (visible-scope-tags-fn canonical))]
              (when (seq tags) (set tags))))
          (fallback-scope-tags canonical)))))

(defrecord SourcePathSync [ensure-source-paths-fn project-id-for-fn refresh-analysis-fn dump-ts-fn]
  ports/ISourcePathSync
  (-sync-source-paths! [_ project-id project-dir]
    (r/rescue-log "carto/sync-source-paths" {:changed? false}
      (let [res (when (and ensure-source-paths-fn project-dir)
                  (ensure-source-paths-fn project-dir))
            refresh! (fn [tag]
                       (let [sidecar-project-id (when project-id-for-fn
                                                  (project-id-for-fn project-dir))]
                         (when (and refresh-analysis-fn sidecar-project-id)
                           (refresh-analysis-fn sidecar-project-id))
                         ;; scan-state is NOT reset here — sync runs mid-scan
                         ;; inside a seeded :running lifecycle
                         (assoc (or res {}) :changed? true :refreshed tag)))]
        (cond
          (:changed? res)
          (refresh! :config-widened)

          ;; Config already wide but the dump predates it — resolve-lsp-data
          ;; would serve the stale dump forever (kanban 20260629195812).
          (let [sidecar-project-id (when project-id-for-fn
                                     (project-id-for-fn project-dir))
                dump-ts (when (and dump-ts-fn sidecar-project-id)
                          (dump-ts-fn sidecar-project-id))
                mtimes  (when project-dir
                          (keep (fn [rel]
                                  (let [f (java.io.File. (str project-dir) ^String rel)]
                                    (when (.exists f) (.lastModified f))))
                                [".lsp/config.edn" "deps.edn"]))]
            (source-paths/dump-stale? dump-ts mtimes))
          (refresh! :stale-dump)

          :else
          (or res {:changed? false}))))))

(defn resolve-source-path-sync
  "Build the source-path synchronization adapter."
  []
  (->SourcePathSync
   (resolve-fn 'hive-carto.cartography.source-paths/ensure-source-paths!)
   (resolve-fn 'lsp-mcp.cache/project-id-for)
   (resolve-fn 'lsp-mcp.sidecar/refresh-analysis!)
   (when-let [read-meta (resolve-fn 'lsp-mcp.cache/read-meta)]
     (fn [sidecar-project-id] (:timestamp (read-meta sidecar-project-id))))))

(defrecord AtomProgressSink []
  ports/IProgressSink
  (-reset-progress! [_ project-id files-total]
    (progress/reset-progress! project-id files-total))
  (-mark-queued! [_ project-id position total]
    (progress/mark-queued! project-id position total))
  (-set-phase! [_ project-id phase]
    (progress/set-phase! project-id phase))
  (-mark-throttled! [_ project-id heap-pct wait-max-ms]
    (progress/mark-throttled! project-id heap-pct wait-max-ms))
  (-tick-files-seen! [_ project-id]
    (progress/tick-files-seen! project-id))
  (-progress [_ project-id]
    (progress/progress project-id))
  (-mark-started! [_ project-id]
    (progress/mark-started! project-id))
  (-begin-embedding! [_ project-id batch batches forms]
    (progress/begin-embedding! project-id batch batches forms))
  (-plan-chunks! [_ project-id n]
    (progress/plan-chunks! project-id n))
  (-tick-chunk! [_ project-id entries]
    (progress/tick-chunk! project-id entries)))

(defn resolve-progress-sink
  "Build the atom-backed IProgressSink adapter."
  []
  (->AtomProgressSink))

(defn resolve-scope-resolver
  "Build the HCR-backed `IScopeResolver`.

   The HCR function remains late-bound so hive-knowledge stays compile-time
   independent from hive-mcp. Missing HCR degrades inside `HcrScopeResolver` to
   the old self-scope emission contract."
  []
  (->HcrScopeResolver
   (resolve-fn 'hive-mcp.knowledge-graph.scope/visible-scope-tags)
   carto-config/canonical-project-id))

(defrecord DiskLocationResolver []
  ports/ILocationResolver
  (-project-dir [_ project-id]
    (or (when-let [query-fn (resolve-fn 'hive-mcp.project.tree/query-project-by-id)]
          (:project/path (query-fn project-id)))
        (when (and (string? project-id)
                   (let [f (java.io.File. ^String project-id)]
                     (and (.isAbsolute f) (.exists f) (.isDirectory f))))
          project-id)
        (let [hive-root (or (System/getenv "HIVE_ROOT")
                            (str (System/getProperty "user.home") "/PP/hive"))]
          (some #(when (.exists (java.io.File. ^String %)) %)
                [(str hive-root "/" project-id)
                 (str hive-root "/" project-id "-gitea")]))))
  (-workspace-root [_]
    (when-let [f (resolve-fn 'lsp-mcp.cache/workspace-root)]
      (r/rescue nil (str (f))))))

(defrecord FsProbe []
  ports/IFileProbe
  (-exists? [_ path]
    (boolean (when path (.exists (java.io.File. ^String path)))))
  (-project-has-clj-sources? [_ project-dir]
    (r/rescue false
      (boolean
        (when (and project-dir (.isDirectory (java.io.File. ^String project-dir)))
          (let [roots (or (r/rescue nil (structural/discover-source-roots project-dir))
                          ["src" "test"])]
            (some (fn [root]
                    (let [d (java.io.File. ^String (str project-dir "/" root))]
                      (and (.isDirectory d)
                           (some (fn [^java.io.File f]
                                   (and (.isFile f)
                                        (let [n (.getName f)]
                                          (or (.endsWith n ".clj")
                                              (.endsWith n ".cljc")
                                              (.endsWith n ".cljs")))))
                                 (file-seq d)))))
                  roots))))))
  (-list-source-files [_ project-dir exts]
    (r/rescue []
      (if (and project-dir (.isDirectory (java.io.File. ^String project-dir)))
        (let [roots (or (r/rescue nil (structural/discover-source-roots project-dir))
                        ["src" "test"])]
          (->> roots
               (mapcat (fn [root]
                         (let [d (java.io.File. ^String (str project-dir "/" root))]
                           (when (.isDirectory d) (file-seq d)))))
               (filter (fn [^java.io.File f]
                         (and (.isFile f)
                              (let [n (.getName f)]
                                (boolean (some (fn [^String e] (.endsWith n e)) exts))))))
               (map (fn [^java.io.File f] (.getAbsolutePath f)))
               distinct
               vec))
        [])))
  (-list-edn-files [_ project-dir]
    (r/rescue []
      (if (and project-dir (.isDirectory (java.io.File. ^String project-dir)))
        (let [max-bytes (carto-config/edn-max-bytes)
              prune?    #{".git" "target" ".cpcache" "node_modules"}
              files     (java.util.ArrayList.)
              oversize  (java.util.ArrayList.)
              visitor   (proxy [java.nio.file.SimpleFileVisitor] []
                          (preVisitDirectory [dir _attrs]
                            ;; Prune the vendored trees at the DIRECTORY, not
                            ;; per-file: .clj-kondo/imports holds thousands of
                            ;; configs, and walking them only to discard each
                            ;; one pays the stat cost anyway.
                            (if (or (contains? prune? (str (.getFileName ^java.nio.file.Path dir)))
                                    (carto-config/vendored-edn? (str dir "/")))
                              java.nio.file.FileVisitResult/SKIP_SUBTREE
                              java.nio.file.FileVisitResult/CONTINUE))
                          (visitFile [file attrs]
                            (let [nm (str (.getFileName ^java.nio.file.Path file))]
                              (when (and (.isRegularFile ^java.nio.file.attribute.BasicFileAttributes attrs)
                                         (.endsWith nm ".edn"))
                                (if (<= (.size ^java.nio.file.attribute.BasicFileAttributes attrs) (long max-bytes))
                                  (.add files (.toString ^java.nio.file.Path file))
                                  (.add oversize (.toString ^java.nio.file.Path file)))))
                            java.nio.file.FileVisitResult/CONTINUE)
                          (visitFileFailed [_file _exc]
                            java.nio.file.FileVisitResult/CONTINUE)
                          ;; A per-directory IOException surfaces here (exc non-nil),
                          ;; NOT via a thrown exception; returning CONTINUE keeps the
                          ;; walk alive so one unreadable dir can't zero all discovery.
                          (postVisitDirectory [_dir _exc]
                            java.nio.file.FileVisitResult/CONTINUE))
              _         (java.nio.file.Files/walkFileTree
                          (java.nio.file.Paths/get ^String project-dir (into-array String []))
                          (java.util.EnumSet/noneOf java.nio.file.FileVisitOption)
                          Integer/MAX_VALUE
                          visitor)
              abss      (vec files)
              rel       (fn [abs] (carto-config/project-rel-path project-dir abs))
              rels      (map rel abss)
              ;; -z: NUL-delimit BOTH stdin paths and stdout, so a path containing a
              ;; literal newline can't split into two (bypassing the ignore check).
              gitign    (r/rescue #{}
                          (if (empty? rels)
                            #{}
                            (let [{:keys [exit out]} (shell/sh "git" "-C" (str project-dir)
                                                               "check-ignore" "-z" "--stdin"
                                                               :in (str/join "\u0000" rels))]
                              (if (zero? exit)
                                (set (remove str/blank? (str/split out #"\u0000")))
                                #{}))))
              ignore?   (carto-config/ignore-pred project-dir)]
          (when (pos? (.size oversize))
            (log/warn "carto EDN discovery: skipping" (.size oversize)
                      "file(s) above the" max-bytes "byte cap"))
          (->> abss
               (remove (fn [^String abs]
                         (let [r (rel abs)]
                           (or (carto-config/vendored-edn? abs)
                               (contains? gitign r)
                               (ignore? r)))))
               distinct
               vec))
        []))))

(defrecord RegistrySentinelBackend []
  ports/ISentinelStore
  (-active-backend [_]
    ;; hive-spi (committed dep) first, hive-mcp.protocols.memory alias second:
    ;; both name the same vars, so the SPI probe is what keeps the pin working
    ;; off the host classpath.
    (let [registry-fn (or (resolve-fn 'hive-spi.memory.registry/registered-stores)
                          (resolve-fn 'hive-mcp.protocols.memory/registered-stores))
          store       (when registry-fn (get (registry-fn) :carto))
          status-fn   (or (resolve-fn 'hive-spi.memory.ports/store-status)
                          (resolve-fn 'hive-mcp.protocols.memory/store-status))
          status-be   (when (and store status-fn)
                        (r/rescue nil (:backend (status-fn store))))]
      (when store
        (cond
          (keyword? status-be) status-be
          (string?  status-be) (keyword status-be)
          (:backend-key store) (:backend-key store)
          :else (-> store class .getSimpleName keyword))))))

(defn resolve-bulk-query-fn
  "Build the raw vectordb-facade bulk query closure the snippet-index bulk
   resolver injects — (fn [{:keys [tags limit project-id output-fields]}] -> seq)
   — or nil when the query bridge is unavailable (degraded env). :limit :all
   walks every matching row page by page; :output-fields projects them."
  []
  (when-let [qfn (resolve-fn 'hive-carto.cartography.vectordb-facade/query-entries)]
    (fn [{:keys [tags limit project-id output-fields]}]
      (qfn :tags tags :limit limit :project-id project-id
           :output-fields output-fields))))

(defn resolve-hash-fn
  "Resolve the vectordb-facade content-hash fn (entry content -> hash string),
   or nil when the bridge is unavailable (degraded env)."
  []
  (resolve-fn 'hive-carto.cartography.vectordb-facade/content-hash))

;; =============================================================================
;; Contracts. This is the composition root: most fns answer a port adapter, a
;; late-bound fn or nil (degraded env), so their outputs are named by the port
;; they satisfy. Project ids and paths pool real and absent spellings.
;; =============================================================================

(def ProjectId
  "A project scope id, path or worktree scope id."
  [:string {:gen/elements ["hive-carto" "global" "/tmp/carto-no-such-project" "hive-carto@topic"]}])

(def ScopeTags
  "A set of scope:... tags."
  [:set [:string {:gen/elements ["scope:global" "scope:project:hive-carto"]}]])

(def Tags
  "Entry tags."
  [:sequential [:string {:gen/elements ["carto" "ns:a.b" "scope:project:x" "qn:a.b/c"]}]])

(defn- satisfies-port [proto] [:fn {:error/message (str "an " proto)} #(satisfies? proto %)])

(m/=> resolve-fn [:=> [:cat :symbol] [:maybe ifn?]])
(m/=> sidecar-degradation [:=> [:cat :any] [:maybe [:map [:degraded :keyword] [:log-path :string] [:warning :string]]]])
(m/=> sidecar-fresh? [:=> [:cat :any] :boolean])
(m/=> warm-sidecar! [:=> [:cat :any] :any])
(m/=> gated-lsp-data [:function
                      [:=> [:cat map?] :any]
                      [:=> [:cat ifn? map?] :any]])
(m/=> compute-scope-tags [:=> [:cat ProjectId] ScopeTags])
(m/=> inject-scope-tags [:function
                         [:=> [:cat [:maybe Tags] ProjectId] [:vector :string]]
                         [:=> [:cat [:fn {:error/message "an IScopeResolver"
                                          :gen/elements [(->HcrScopeResolver nil identity)
                                                         (->HcrScopeResolver (fn [_] #{"scope:project:stub"}) identity)]}
                                     #(satisfies? ports/IScopeResolver %)]
                               [:maybe Tags] ProjectId]
                          [:vector :string]]])
(m/=> scope-bucket [:=> [:cat ProjectId] [:sequential :string]])
(m/=> resolve-snippet-store [:=> [:cat ProjectId] [:maybe (satisfies-port ports/ISnippetStore)]])
(m/=> resolve-entry-indexer [:=> [:cat] [:maybe (satisfies-port ports/IEntryIndexer)]])
(m/=> resolve-find-existing-fn [:=> [:cat] ifn?])
(m/=> resolve-find-existing-batch-fn [:=> [:cat] [:maybe ifn?]])
(m/=> resolve-position-writer [:=> [:cat] [:maybe ifn?]])
(m/=> resolve-emit-fn [:=> [:cat] ifn?])
(m/=> resolve-store [:=> [:cat ProjectId]
                     [:maybe [:map [:query ifn?] [:add! ifn?] [:delete! ifn?] [:emit! ifn?]
                              [:delete-many! {:optional true} ifn?]]]])
(m/=> resolve-edge-transact [:=> [:cat] [:maybe (satisfies-port ports/IEdgeTransactor)]])
(m/=> get-outline [:=> [:cat [:maybe :string]] [:maybe map?]])
(m/=> analyzer-available? [:=> [:cat] :boolean])
(m/=> resolve-source-path-sync [:=> [:cat] (satisfies-port ports/ISourcePathSync)])
(m/=> resolve-progress-sink [:=> [:cat] (satisfies-port ports/IProgressSink)])
(m/=> resolve-scope-resolver [:=> [:cat] (satisfies-port ports/IScopeResolver)])
(m/=> resolve-bulk-query-fn [:=> [:cat] [:maybe ifn?]])
(m/=> resolve-hash-fn [:=> [:cat] [:maybe ifn?]])