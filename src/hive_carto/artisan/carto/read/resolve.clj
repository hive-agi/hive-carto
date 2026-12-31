;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.read.resolve
  "Foundation of the carto read path: resolve a qualified name to its
   snippet entry + source location, under a hard time budget.

   Implements ISnippetResolver via `default-resolver`. Reads via memory
   store + KG slot queries; never mutates.

   Belongs to the `read/` stratum (CPPB Collect)."
  (:require [hive-carto.resolve :as lazy]
            [hive-carto.cartography.entry-query :as eq]
            [clojure.string :as str]
            [hive-carto.carto-editing.errors :as cerr]
            [hive-carto.carto-editing.protocols :as cp]
            [hive-carto.carto-editing.config :as carto-editing-config]
            [hive-carto.cartography.config :as carto-config]
            [hive-carto.cartography.read-model :as read-model]
            [hive-carto.cartography.scope :as cscope]
            [hive-weave.gate :as gate]
            [hive-weave.pool :as wpool]
            [hive-weave.safe :as ws]
            [hive-system.fs.core :as hfs]
            [hive-dsl.result :as r :refer [rescue]]
            [hive-carto.structural :as structural]
            [hive-shape.fs.ops :as file-ops]
            [hive-carto.carto-editing.locate-leaf :as locate]
            [hive-carto.cartography.scan.tags :as scan-tags]
            [hive-carto.cartography.scan.tier :as tier]
            [hive-carto.cartography.worktree.file-mask :as file-mask]))

(def try-resolve
  "Re-export of `hive-carto.resolve/try-resolve`."
  #'lazy/try-resolve)

(defonce bg-pool
  (delay (wpool/make-pool {:name "carto-bg" :size 2})))

;; =============================================================================
;; Gate — serialize cold Milvus/KG queries from the carto_* MCP tools
;; =============================================================================

(def qn-query-gate
  "Bounded-concurrency gate for carto_* MCP query thunks.

   8 permits (was 1) — single-permit was an absolute serializer: any thunk
   that ran past its budget held the only permit and `future-cancel` from
   `run-budgeted` cannot unwind a thread blocked on uninterruptible qdrant
   gRPC IO, so the gate jammed for the JVM's lifetime. With 8 permits a
   single runaway costs 1/8 throughput instead of 100%.

   30s acquisition timeout retained — burst tolerance for benign contention."
  (gate/gate {:permits    8
              :timeout-ms 30000
              :name       "carto/qn-query"}))

(def mcp-tool-budget-ms
  "Hard wall-clock budget for a single carto_* MCP tool invocation.
   Larger than `snippet-query-budget-ms` because MCP tool calls are
   interactive and tolerate multi-second cold queries + 500-limit tag
   filters + KG edge batch lookups in one call.

   Resolved at namespace-load time via
   `hive-carto.carto-editing.config/tool-budget-ms`, which honors
   caller-overrides > hive-mcp config-file > HIVE_CARTO_TOOL_BUDGET_MS env > 60000."
  (carto-editing-config/tool-budget-ms))
(defn query-memory
  "Query vectordb entries by tags. Returns seq of entries or empty vec.

   Three scope modes (mutually exclusive, first wins):
     * `:scopes` opt (vec str)          — scope spellings read in ONE query,
       answered in spelling order (`entry-query/query-entries`).
     * `:project-ids` opt (vec str)     — multi-scope OR-filter. Pushes
       through to the carto-facade as `:project-ids`, which in turn maps
       to a Qdrant `project-id IN [...]` predicate.
     * `project-id` (string)            — single-scope filter (legacy).

   Empty/nil `:project-ids` degrades to single-scope. Wired in for an earlier bug report — carto_search :scopes plumbing.

   `:output-fields` projects the rows (read only what you use); `:limit
   :all` reads every match, page by page (`entry-query/query-entries`)."
  [tags project-id & {:keys [limit project-ids scopes output-fields] :or {limit 200}}]
  (eq/query-entries tags {:project-id    project-id
                          :project-ids   project-ids
                          :scopes        scopes
                          :limit         limit
                          :output-fields output-fields
                          :query-fn      (try-resolve eq/facade-sym)}))

(defn get-entry [id]
  (when-let [f (try-resolve 'hive-carto.cartography.vectordb-facade/get-entry-by-id)]
    (rescue nil
      (f id))))

(defn get-entries
  "Batch form of `get-entry`: entries for `ids` in one facade call, or nil when
   the facade is unreachable or throws. Callers treat nil as 'prefetch
   unavailable' and fall back to per-id reads."
  [ids]
  (when-let [f (try-resolve 'hive-carto.cartography.vectordb-facade/get-entries-by-ids)]
    (rescue nil
      (f ids))))

(defn extract-form
  "Matched form map for `form-name` in `file-path`, or nil.

   Reads through the `hive-carto.structural` seam; answers nil on an
   {:error ...} answer or any throw."
  [file-path form-name]
  (rescue nil
    (let [result (structural/extract-form {:file file-path :name form-name})]
      (when-not (:error result) result))))

;; =============================================================================
;; Tag Helpers
;; =============================================================================

(defn extract-tag
  "Extract value from a prefixed tag, e.g. (extract-tag \"ns:\" tags) -> \"ns\"

   Re-export of `scan.tags/extract-tag`; must remain a var."
  [prefix tags]
  (scan-tags/extract-tag prefix tags))

;; =============================================================================
;; Budget wrapper — run cold-query thunk under qn-query-gate + deref-safe
;; =============================================================================

(defn run-budgeted
  "Run `thunk` under the qn-query-gate with a hard wall-clock budget.
   On timeout returns `timeout-val`. Records a :carto/* Result via
   errors/record-result! for MCP status surfacing.

   Cancels the underlying future on budget exhaustion so a runaway thunk
   cannot poison subsequent calls by holding the gate (1-permit semaphore)
   indefinitely. Without cancellation a single budget overrun jammed every
   downstream carto query until the JVM was restarted."
  [stage thunk timeout-val]
  (let [budget-ms mcp-tool-budget-ms
        fut       (future
                    (try
                      (gate/with-gate qn-query-gate (thunk))
                      (catch Exception e
                        (cerr/record-result!
                         stage
                         (cerr/carto-err :carto/query-failed
                                         {:stage stage :message (ex-message e)}))
                        timeout-val)))
        result    (ws/deref-safe fut budget-ms ::warming)]
    (if (= result ::warming)
      (let [_   (future-cancel fut)
            err (cerr/carto-err :carto/budget-exhausted
                                {:stage stage :budget-ms budget-ms})]
        (cerr/record-result! stage err)
        (cerr/attach-result timeout-val err))
      (do
        ;; Surface the per-call Result to the carto-editing-status snapshot.
        (when-let [r (cerr/result-of result)]
          (cerr/record-result! stage r))
        result))))

;; =============================================================================
;; Scope canonicalization — single source shared with the Repository read path
;; =============================================================================

;; Read-path scope canonicalization lives in the single-source
;; `cartography.scope` (the SlotRepository + every carto read handler bucket
;; scope through it). Re-exported here so the artisan read sub-namespaces
;; (edge-helpers, search, callees) reach it via `resolve/...` without each
;; depending on cartography.scope directly. See an earlier bug report.
(def canonical-pid  #'cscope/canonical-pid)
(def resolve-scope  #'cscope/resolve-scope)

(defn- source-root-candidates
  "Relative source roots to probe when resolving an `ns:` tag under
   `project-dir`, `src` and `test` first.

   Everything past those two comes from
   `hive-shape.fs.ops/discover-source-roots` — deps.edn `:paths` plus every
   alias `:extra-paths`, the `.hive-project.edn` `:carto :source-roots` walk-up
   chain, and the on-disk src/test/dev fallback, each filtered to directories
   that exist. Never throws; degrades to [\"src\" \"test\"]."
  [project-dir]
  (into ["src" "test"]
        (comp (filter string?) (remove #{"src" "test"}) (distinct))
        (rescue nil (file-ops/discover-source-roots project-dir))))

;; =============================================================================
;; Shared qn resolver — DRY with carto-resolve interceptor
;; =============================================================================

(defn snippet->location
  "Derive {:file :line :col [:end-line] :form-text} from a carto snippet entry.

   Three paths, tried in order:
     1. a FOREIGN-tier `file:` tag naming an existing absolute file, answered
        from the entry's own `file:`/`line:`/`end-line:` tags;
     2. the entry's own `file:` tag, located through `locate-leaf`, so edn
        key-path entries also answer :leaf?/:target-line/:target-col;
     3. `ns:`-driven candidate search under `source-root-candidates`.

   `:end-line` is present only where a path established it, never inferred
   from `:line`.

   Returns nil when the ns tag and the file tag both fail to name a file on
   disk. Absolute path scopes are accepted directly; project-id scopes still
   resolve through the project tree."
  [snippet project-id]
  (let [tags          (or (:tags snippet) [])
        qn            (extract-tag "qn:" tags)
        ns-tag        (extract-tag "ns:" tags)
        file-tag      (extract-tag "file:" tags)
        semantic?     (some #{"source:semantic"} tags)
        short-name    (when qn (last (str/split qn #"/")))
        on-disk?      (fn [] (and file-tag
                                  (:ok (hfs/absolute? file-tag))
                                  (:ok (hfs/file? file-tag))))
        effective-pid (or (:project-id snippet)
                          project-id
                          (carto-config/resolve-scope-or-pwd nil))]
    (or (when (and semantic? (string? (:content snippet)))
          {:file      (when (on-disk?) file-tag)
           :line      1
           :col       1
           :form-text (:content snippet)})
        (when (and (not (tier/clojure-tier-file? file-tag)) (on-disk?))
          (cond-> {:file file-tag
                   :line (or (some-> (extract-tag "line:" tags) parse-long) 1)
                   :col  1}
            (extract-tag "end-line:" tags)
            (assoc :end-line (parse-long (extract-tag "end-line:" tags)))))
        (when (and qn (on-disk?))
          (rescue nil (locate/locate-leaf snippet qn file-tag)))
        (when (and ns-tag short-name)
          (let [project-dir (carto-config/scope->project-dir effective-pid)
                candidates  (file-ops/ns->file-candidates
                             ns-tag
                             (source-root-candidates project-dir))
                actual-file (some (fn [candidate]
                                    (let [full (:ok (hfs/resolve-path project-dir candidate))]
                                      (when (and full (:ok (hfs/file? full)))
                                        full)))
                                  candidates)]
            (when actual-file
              (if-let [form-data (extract-form actual-file short-name)]
                (cond-> {:file      actual-file
                         :line      (:start-line form-data)
                         :col       1
                         :form-text (:form-str form-data)}
                  (:end-line form-data) (assoc :end-line (:end-line form-data)))
                {:file actual-file :line 1 :col 1})))))))

(declare resolve-qn-uncached)

(def ^:private qn-cache-max
  "Resolutions held before the cache is cleared wholesale."
  20000)

(def ^:private qn-cache-ttl-ms
  "Longest a resolution answers without being recomputed."
  30000)

(defonce ^:private qn-cache (atom {}))

(defn- file-stamp
  "[mtime size] of `path`, or nil when there is no file."
  [path]
  (when path
    (let [f (java.io.File. ^String path)]
      (when (.isFile f) [(.lastModified f) (.length f)]))))

(defn clear-qn-cache!
  "Forget every cached qn resolution. Returns nil."
  []
  (reset! qn-cache {})
  nil)

(defn resolve-qn-raw
  "`resolve-qn-uncached`, answered from a cache while the answer is provably
   current.

   A resolution costs one or two store tag queries, an entry hydration and a
   parse of the located file, and callers/callees/definition/read-form each
   pay it per call. A cached resolution is reused only while ALL hold:
     - the :carto store has not been written for the caller's scope or the
       entry's own project since the resolution began (read-model write
       generations, captured BEFORE the store was read),
     - the located file's (mtime, size) is unchanged, so its line numbers
       still describe the file on disk,
     - it is younger than `qn-cache-ttl-ms`,
     - the store query and entry fetch functions are the same ones (a test
       stub or a reload never reads another's answer).
   Misses are not cached: a qn that is not indexed yet must be found the
   moment a scan indexes it."
  [qn project-id]
  (let [source [query-memory get-entry]
        k      [qn (canonical-pid project-id)]
        now    (System/currentTimeMillis)
        cached (get @qn-cache k)]
    (if (and cached
             (= source (:source cached))
             (< (- now (long (:at cached))) (long qn-cache-ttl-ms))
             (= (:generation cached) (read-model/generation-token (:pids cached)))
             (= (:stamp cached) (file-stamp (get-in cached [:value :location :file]))))
      (:value cached)
      (let [before (read-model/generation-snapshot)
            value  (resolve-qn-uncached qn project-id)]
        (when value
          ;; The pids the answer depends on (the caller's scope and the entry's
          ;; own project) are known only now, but their generations are read
          ;; from the snapshot taken BEFORE the store was queried, so a write
          ;; that landed during the resolution invalidates it at once.
          (let [pids  (vec (distinct (remove nil? [(canonical-pid project-id)
                                                   (get-in value [:snippet :project-id])])))
                stamp (file-stamp (get-in value [:location :file]))]
            ;; A file modified within the last 2 s could change again with the
            ;; same (mtime, size) inside the timestamp granularity: not cached.
            (when-not (and stamp (< (- now (long (first stamp))) 2000))
             (swap! qn-cache (fn [m]
                              (assoc (if (>= (count m) qn-cache-max) {} m)
                                     k {:value      value
                                        :source     source
                                        :at         now
                                        :pids       pids
                                        :generation (read-model/generation-token before pids)
                                        :stamp      stamp}))))))
        value))))

(defn- qn-matcher [qn-tag pid scopes]
  (let [allowed (when pid (set (map canonical-pid scopes)))]
    (fn [entry]
      (and (some #(= qn-tag %) (:tags entry))
           (or (nil? pid)
               (and (:project-id entry)
                    (contains? allowed (canonical-pid (:project-id entry)))))))))

(defn- matching-qn-rows [ns-tag qn-tag scopes match?]
  (let [limit (* 100 (max 1 (count scopes)))
        rows  (fn [tags fields]
                (into [] (filter match?)
                      (query-memory tags nil :scopes scopes :limit limit
                                    :output-fields fields)))]
    (or (seq (rows ["carto" ns-tag qn-tag] nil))
        (rows ["carto" ns-tag] [:id :tags :project-id]))))

(defn resolve-qn-uncached
  "Resolve a qn to its snippet, location and matching entry ids. No gate or
   budget; call from inside a `run-budgeted` thunk.

   Try the exact qn tag in the namespace, falling back to a projected
   namespace query on a miss. Never retry outside an explicit scope.
   Worktrees inherit unshadowed rows from their parent; duplicate ids are
   retained so edge lookups can union their results."
  [qn project-id]
  (when-let [slash-idx (str/last-index-of qn "/")]
    (let [scope (when-not (= "all" project-id) project-id)
          {:keys [pid scopes]} (resolve-scope scope)
          ns-tag (str "ns:" (subs qn 0 slash-idx))
          qn-tag (str "qn:" qn)
          match? (qn-matcher qn-tag pid scopes)
          rows   (matching-qn-rows ns-tag qn-tag (when pid scopes) match?)
          matches (distinct (if pid (file-mask/mask-scope-rows pid rows) rows))]
      (when-let [selected (first matches)]
        (let [hydrated (some-> selected :id get-entry)
              snippet  (if (and hydrated (match? hydrated)) hydrated selected)]
          {:qn        qn
           :entry-id  (:id snippet)
           :entry-ids (vec (distinct (map :id matches)))
           :snippet   snippet
           :location  (snippet->location snippet (or pid (:project-id snippet)))})))))

(defn resolve-qn
  "Public qn resolver: budgeted + gated wrapper around `resolve-qn-raw`.
   Stage = :qn-resolve for status surfacing. Returns {:qn :entry-id :snippet
   :location} or nil on miss."
  [qn project-id]
  (let [result (run-budgeted
                :qn-resolve
                #(resolve-qn-raw qn project-id)
                nil)]
    (when (and (some? result) (not= result ::warming))
      result)))

;; =============================================================================
;; Default ISnippetResolver — delegates to `resolve-qn-raw`
;;
;; The carto_* read path (carto-definition / -callers / -callees / -implements)
;; threads an `ISnippetResolver` instance instead of calling `resolve-qn-raw`
;; directly so stub resolvers can exercise the pipeline without Milvus / KG.
;; `default-resolver` is the live implementation used in production.
;; =============================================================================

(def default-resolver
  "Production `ISnippetResolver`. The reify body is the single authorized
   call site for `resolve-qn-raw` from outside this namespace — all carto_*
   readers go through `(cp/resolve-qn default-resolver qn scope)`."
  (reify cp/ISnippetResolver
    (resolve-qn [_ qn scope] (resolve-qn-raw qn scope))))

;; =============================================================================
;; Pure edge helpers — testable units shared across carto-* readers
;; =============================================================================
