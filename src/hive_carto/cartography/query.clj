;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.query
  "Map-first query layer for codebase cartography.

   All queries serve from KG/memory — zero disk IO.
   Presumes scan-project! has been run to populate the map.

   Functions:
   - query-namespace: all forms in a namespace
   - query-function:  function signature + callers + callees
   - query-impact:    KG impact traversal (what breaks)
   - query-stale:     content hash comparison (what changed)
   - get-stored-hashes: raw hash map from memory"
  (:require [hive-carto.cartography.admission :as admission]
            [hive-carto.cartography.entry-query :as eq]
            [hive-carto.cartography.scan :as scan]
            [hive-carto.cartography.scan.tags :as tags]
            [hive-contracts.registry :as contracts]
            [hive-shape.fs.ops :as file-ops]
            [clojure.string :as str]
            [clojure.edn :as edn]
            [hive-spi.log.ports :as log]
            [hive-dsl.result :refer [rescue rescue-log]]
            [hive-shape.fs.source-exts :as ext]
            [hive-carto.cartography.config :as config]
            [hive-carto.cartography.worktree :as wt]
            [hive-carto.cartography.impact-rows :as impact-rows]
            [hive-carto.artisan.carto.read.neighbors :as neighbors]
            [hive-carto.cartography.scan.discovery :as discovery]
            [hive-carto.cartography.scan.universe :as universe]
            [hive-carto.cartography.worktree.inherited-hashes :as inherited-hashes]
            [hive-carto.cartography.worktree.file-mask :as file-mask]))

;; =============================================================================
;; Symbol Resolution (lazy — no compile-time coupling)
;; =============================================================================

(defn- resolve-fn
  "Resolve a symbol via requiring-resolve. Returns the var's fn or nil."
  [sym]
  (rescue nil
    (requiring-resolve sym)))

;; =============================================================================
;; Memory Query Bridge (Chroma CRUD — direct, no JSON round-trip)
;; =============================================================================

(defn- canonical-scope
  "The identity project-id a carto READ must key on.

   `scan-project!` stores under `resolve-scan-scope`'s canonical pid, so a raw
   abs-path scope on the read side matches nothing. Blank and nil pass through
   UNCHANGED — they mean cross-project, and substituting a default here would
   narrow a cross-project read instead of widening a scoped one.

   Idempotent: a short pid is already canonical."
  [scope]
  (if (and (string? scope) (not (str/blank? scope)))
    (config/canonical-project-id scope)
    scope))

(declare resolve-scope-dir)

(defn query-memory
  "Query carto snippet entries by tags via the :carto slot facade, as a READ
   answers them: `entry-query/inherited-rows` (a worktree reads its own rows,
   then its parent's), minus the parent-scope rows whose file the parent's
   universe rejects (`universe/resident-rows`), minus the parent rows for a
   file the worktree owns (`file-mask/mask-scope-rows`: a form the worktree
   deleted from a file it changed answers no read). A row a pre-fix parent
   scan collected from a nested worktree or a git-ignored tree answers no
   read; a worktree's own rows always do. `:universe? false` reads the index
   AS STORED, for the readers that locate a scope from its rows or mask and
   report foreign rows themselves.

   MUST route through the :carto facade, never the default memory slot,
   which silently under-returns.
   `project-id` is canonicalized here, the one chokepoint every read in this
   namespace passes through, so a path-form scope and its pid read the SAME
   rows. Reads WITH content."
  [tags project-id & {:keys [limit universe?] :or {limit 200 universe? true}}]
  (let [pid  (canonical-scope project-id)
        rows (eq/inherited-rows tags pid {:limit limit :query-fn (resolve-fn eq/facade-sym)})]
    (if (and universe? (seq rows))
      (let [parent (wt/parent-of pid)
            rows   (universe/resident-rows rows {:pid      pid
                                                 :parent   parent
                                                 :root     (resolve-scope-dir parent)
                                                 ;; only a row without :project-id needs the
                                                 ;; worktree's own root to be told apart
                                                 :own-root (when (and (not= parent pid)
                                                                      (some (complement :project-id) rows))
                                                             (resolve-scope-dir pid))})]
        (if (not= parent pid)
          (file-mask/mask-scope-rows pid rows)
          rows))
      rows)))

;; =============================================================================
;; KG Query Bridge
;; =============================================================================

(def ^:private kg-handler-syms
  "KG command -> host handler, resolved softly per call."
  {"traverse" 'hive-mcp.tools.kg/handle-kg-traverse})

(defn- query-kg
  "Execute a KG command. Returns parsed response map or nil."
  [{:keys [command] :as params}]
  (when-let [handle (some-> (get kg-handler-syms command) resolve-fn)]
    (try
      (let [raw  (handle (dissoc params :command))
            text (or (:text raw)
                     (get-in raw [:content 0 :text]))]
        (when (and text (string? text))
          (when-let [parse (resolve-fn 'clojure.data.json/read-str)]
            (parse text :key-fn keyword))))
      (catch Exception e
        (log/debug "Cartography KG query failed:" (ex-message e))
        nil))))

;; =============================================================================
;; Tag Extraction Helpers
;; =============================================================================

(defn- extract-tag
  "Extract value from a prefixed tag, e.g. (extract-tag \"ns:\" tags) -> \"some.ns\"

   Re-export of `scan.tags/extract-tag`; must remain a var."
  [prefix tags]
  (tags/extract-tag prefix tags))

;; =============================================================================
;; Node Resolution (node-id -> qualified name via Chroma)
;; =============================================================================

(defn- resolve-node-name
  "Resolve a KG node-id to its qualified name via the active vector-store backend.
   Returns the qn: tag value, or the raw node-id as fallback."
  [node-id]
  (or (some-> (contracts/get-memory-entry node-id)
              :tags
              (->> (extract-tag "qn:")))
      node-id))

(defn- resolve-node-names
  "Resolve a seq of KG traverse results to [{:id str :name str}].
   Deduplicates by node-id."
  [results]
  (->> results
       (map :node-id)
       distinct
       (mapv (fn [nid] {:id nid :name (resolve-node-name nid)}))))

;; =============================================================================
;; Namespace Query
;; =============================================================================

(defn unindexed-ns-markdown
  "The answer `query-namespace` renders for a namespace with no indexed forms
   in `scope`: names the namespace and scope, and the command that indexes
   that scope. Pure."
  [ns-name scope]
  (str "No cartography data for `" ns-name "` in scope `" scope "`. "
       "Index it with `carto auto --scope " scope "`, then query again."))

(defn query-namespace
  "Query all forms in a namespace from the cartography map.

   Returns
     {:namespace str
      :form-count int
      :forms [{:qn str :form-type str :visibility str}]
      :markdown str}.

   `:forms` is a programmatic, ordered seq of every form (protocols first,
   then records/types/multis, defns, defs). `:markdown` is a pre-rendered
   summary for LLM consumption.

   Dedupes by `qn:` tag because rescans may leave multiple physical
   entries for the same qualified name (cleanup is out of scope here)."
  [ns-name {:keys [scope]}]
  (let [project-id (or scope
                       (throw (ex-info "carto: scope required"
                                       {:tag    :carto/missing-scope
                                        :caller 'query-namespace})))
        raw        (query-memory ["carto" (str "ns:" ns-name)] project-id
                                 :limit 2000)
        ;; Dedupe by qn: keep the most recently seen entry per qualified
        ;; name so stale rescan residue does not inflate the count.
        entries    (->> raw
                        (reduce
                         (fn [acc e]
                           (if-let [qn (extract-tag "qn:" (:tags e))]
                             (assoc acc qn e)
                             acc))
                         {})
                        vals)]
    (if (seq entries)
      (let [;; Group by form type
            by-type (group-by #(extract-tag "form:" (:tags %)) entries)
            ;; Order: protocols first, then records, defns, defs, rest
            ordered (remove nil?
                            (concat (get by-type "defprotocol")
                                    (get by-type "defrecord")
                                    (get by-type "deftype")
                                    (get by-type "defmulti")
                                    (get by-type "defn")
                                    (get by-type "defn-")
                                    (get by-type "defmacro")
                                    (get by-type "def")
                                    (get by-type "defonce")))
            ;; Build type summary
            type-summary (->> by-type
                              (sort-by (comp - count val))
                              (map (fn [[t es]] (str (count es) " " t)))
                              (str/join ", "))
            ;; Project entries to programmatic form data
            entry->form  (fn [e]
                           {:qn         (extract-tag "qn:" (:tags e))
                            :form-type  (extract-tag "form:" (:tags e))
                            :visibility (extract-tag "vis:" (:tags e))})
            forms        (mapv entry->form ordered)
            ;; Format each entry
            format-entry (fn [e]
                           (let [vis (extract-tag "vis:" (:tags e))]
                             (str (when (= vis "private") "^:private ")
                                  "```clojure\n"
                                  (:content e)
                                  "\n```")))
            md (str "## " ns-name "\n\n"
                    (count entries) " forms (" type-summary ")\n\n"
                    (str/join "\n\n" (map format-entry ordered)))]
        {:namespace  ns-name
         :form-count (count entries)
         :forms      forms
         :markdown   md})
      {:namespace  ns-name
       :form-count 0
       :forms      []
       :markdown   (unindexed-ns-markdown ns-name project-id)})))

;; =============================================================================
;; Function Query
;; =============================================================================

(defn query-function
  "Query a specific function with callers/callees from KG.
   Returns {:function str :entry-id str :callers int :callees int :markdown str}."
  [qualified-name {:keys [scope]}]
  (let [project-id (or scope
                       (throw (ex-info "carto: scope required"
                                       {:tag    :carto/missing-scope
                                        :caller 'query-function})))
        entries    (query-memory ["carto" (str "qn:" qualified-name)] project-id
                                 :limit 1)]
    (if-let [entry (first entries)]
      (let [entry-id (:id entry)
            ;; KG: incoming depends-on edges = callers
            callers  (when entry-id
                       (query-kg {:command    "traverse"
                                  :start_node entry-id
                                  :direction  "incoming"
                                  :relations  ["depends-on"]}))
            ;; KG: outgoing depends-on edges = callees
            callees  (when entry-id
                       (query-kg {:command    "traverse"
                                  :start_node entry-id
                                  :direction  "outgoing"
                                  :relations  ["depends-on"]}))
            ;; KG: incoming implements edges = protocol implementations
            impls    (when entry-id
                       (query-kg {:command    "traverse"
                                  :start_node entry-id
                                  :direction  "incoming"
                                  :relations  ["implements"]}))
            caller-nodes (resolve-node-names (:results callers))
            callee-nodes (resolve-node-names (:results callees))
            impl-nodes   (resolve-node-names (:results impls))
            md (str "## " qualified-name "\n\n"
                    "```clojure\n" (:content entry) "\n```\n\n"
                    (when (seq caller-nodes)
                      (str "### Callers (" (count caller-nodes) ")\n"
                           (str/join "\n"
                                     (map #(str "- " (:name %)) caller-nodes))
                           "\n\n"))
                    (when (seq callee-nodes)
                      (str "### Callees (" (count callee-nodes) ")\n"
                           (str/join "\n"
                                     (map #(str "- " (:name %)) callee-nodes))
                           "\n\n"))
                    (when (seq impl-nodes)
                      (str "### Implementations (" (count impl-nodes) ")\n"
                           (str/join "\n"
                                     (map #(str "- " (:name %)) impl-nodes))
                           "\n\n")))]
        {:function   qualified-name
         :entry-id   entry-id
         :callers    (count caller-nodes)
         :callees    (count callee-nodes)
         :markdown   md})
      {:function   qualified-name
       :callers    0
       :callees    0
       :markdown   (str "No cartography data for `" qualified-name
                        "`. Run `carto scan` first.")})))

;; =============================================================================
;; Impact Query
;; =============================================================================

(defn impact-levels
  "Breadth-first levels of incoming dependents, PURE given `callers-fn`.

   `callers-fn` is (qn -> rows | nil) where a row carries at least `:qn`. nil
   means the qn has no carto entry: at the ROOT that is a miss and the whole
   answer is nil, deeper it is simply a leaf.

   Returns a vector of levels — level 0 the DIRECT dependents, each later level
   one hop further out, every qn appearing at most once and `target` never
   appearing at all, so a cycle terminates instead of recurring. A later level
   keeps, per qn, the row with the strongest edge kind
   (`impact-rows/stronger-edge`).

   The 4-arity expands a whole level at once: `root-fn` (qn -> rows | nil)
   answers the root, and `frontier-fn` (fn [level-rows raw-rows] -> rows)
   answers every dependent of a level in one go. `raw-rows` are that level's
   rows BEFORE de-duplication by qn, so a qn indexed under more than one entry
   id still contributes every id. The 3-arity is the 4-arity with one
   `callers-fn` call per qn."
  ([target max-depth callers-fn]
   (impact-levels target max-depth callers-fn
                  (fn [rows _raw]
                    (mapcat (fn [qn]
                              (admission/check-cancelled!)
                              (or (callers-fn qn) []))
                            (mapv :qn rows)))))
  ([target max-depth root-fn frontier-fn]
   (when-let [root (root-fn target)]
     (loop [rows   (vec root)
            raw    (vec root)
            seen   (into #{target} (map :qn) root)
            levels [(vec root)]
            d      2]
       (if (or (> d max-depth) (empty? rows))
         levels
         (let [fresh (into []
                           (remove (fn [row] (contains? seen (:qn row))))
                           (do (admission/check-cancelled!)
                               (frontier-fn rows raw)))
               next  (->> fresh
                          (reduce (fn [acc row]
                                    (assoc acc (:qn row)
                                           (if-let [prev (get acc (:qn row))]
                                             (impact-rows/stronger-edge prev row)
                                             row)))
                                  {})
                          vals
                          vec)]
           (if (empty? next)
             levels
             (recur next
                    fresh
                    (into seen (map :qn) next)
                    (conj levels next)
                    (inc d)))))))))

(defn query-impact
  "Impact analysis: what depends on `target`, over the SAME stored :depends-on
   edges `carto callers` reads.

   Returns {:dependents :depth :direct :hops :summary}. `:direct` maps edge
   kind to sorted qns (`impact-rows/by-via`), the hop-1 dependents. `:hops`
   maps each further hop distance (2..depth) to its own by-via map
   (`impact-rows/by-hop`), so every dependent carries the exact number of
   edges that reach it. `:summary` is one coverage line with a count per hop.
   A qn with no carto entry is a MISS (`:dependents 0`, no `:direct`, a scan
   hint in `:summary`), distinct from an indexed form that genuinely has no
   dependents.

   `:rows-fn` (rows -> rows, default identity) narrows every level's edge rows
   before they are walked; the handler passes its scope filter here."
  [target {:keys [scope depth rows-fn]}]
  (let [project-id (or scope
                       (throw (ex-info "carto: scope required"
                                       {:tag    :carto/missing-scope
                                        :caller 'query-impact})))
        max-depth  (or depth 2)
        narrow     (fn [rows] (some-> rows ((or rows-fn identity))))
        ;; One resolve for the root, then one edge read and one entry batch per
        ;; LEVEL, over the entry ids the previous level already carries,
        ;; instead of a resolve + edge read + entry batch per dependent.
        levels     (impact-levels
                    target max-depth
                    (fn [qn] (narrow (neighbors/neighbor-rows :in {:qn qn :scope project-id})))
                    (fn [_rows raw]
                      (narrow (neighbors/neighbor-rows-of-ids :in (keep :id raw)
                                                              {:scope project-id}))))]
    (if (nil? levels)
      {:dependents 0
       :depth      max-depth
       :summary    "no carto entry for this target; run `carto scan` first"}
      (let [direct (impact-rows/by-via (first levels))
            hops   (impact-rows/by-hop levels)]
        {:dependents (+ (count (mapcat val direct))
                        (count (mapcat (comp #(mapcat val %) val) hops)))
         :depth      max-depth
         :direct     direct
         :hops       hops
         :summary    (impact-rows/summary direct hops max-depth)}))))

;; =============================================================================
;; Stored Hashes
;; =============================================================================

(defn get-stored-hashes
  "Load stored content hashes from memory.

   Primary layout (current): one carto entry per file, tagged
     [\"carto\" \"hash\" \"file:<path>\" \"sha:<hex>\"]
   with :content also = sha256-hex for legacy readers. Reconstructs the
   {file → sha} map by reading the `sha:` tag via `scan/entry-sha`,
   which falls back to `:content` for legacy entries that pre-date the
   tag. Reading from a tag (instead of `:content`) is required because
   the qdrant carto backend's `query-entries` payload projection
   excludes `:content` (an earlier bug report — caused
   `:total-tracked 0` after an apparently-successful scan).

   Backward-compat: if no per-file entries are present, falls back to the
   legacy single-blob layout tagged [\"carto\" \"hashes\"] with :content as
   a pr-str'd map. The next store-hashes! call migrates and deletes that
   blob. If both layouts exist (transitional state), per-file takes
   precedence and the legacy payload is merged underneath.

   `:hash-tag` selects the TIER to read (default `tags/perfile-hash-tag`, the
   Clojure tier). The polyglot tier lives under `tags/polyglot-hash-tag` and
   has no legacy layout, so the legacy blob is only consulted for the default
   tier — reading it for another tier would silently merge Clojure paths into
   a polyglot answer.

   Reads the index AS STORED (`:universe? false`): `query-stale` masks the
   files outside the scope universe and REPORTS them so a sync can reap them,
   and a masked input would hide both.

   Returns map of {file-path -> sha256-hash} (empty map on total miss)."
  [{:keys [scope hash-tag]}]
  (let [project-id  (or scope
                        (throw (ex-info "carto: scope required"
                                        {:tag    :carto/missing-scope
                                         :caller 'get-stored-hashes})))
        hash-tag    (or hash-tag tags/perfile-hash-tag)
        default?    (= hash-tag tags/perfile-hash-tag)
        perfile     (query-memory ["carto" hash-tag] project-id
                                  :limit 10000 :universe? false)
        perfile-map (reduce
                      (fn [acc e]
                        (if-let [fp (scan/entry-file-path e)]
                          (if-let [sha (scan/entry-sha e)]
                            (assoc acc fp sha)
                            acc)
                          acc))
                      {}
                      perfile)
        legacy-map  (if-not default?
                      {}
                      (let [legacy (query-memory ["carto" "hashes"] project-id
                                                 :limit 1 :universe? false)]
                        (if-let [entry (first legacy)]
                          (rescue-log "get-stored-hashes"
                            {}
                            (edn/read-string (:content entry)))
                          {})))]
    ;; Per-file wins when both are present (transitional migration state).
    (merge legacy-map perfile-map)))

(defn indexed-file-paths
  "Up to `:limit` absolute file paths the index already holds for `project-id`,
   read from the per-file hash entries AS STORED (`:universe? false`): this is
   how `config/scope->project-dir` places a scope, and the read projection's
   mask needs that very place, so the mask must not sit on this path.

   Reads the Clojure tier first and falls back to the polyglot tier, so a
   scope indexed only by the foreign leg still answers. Unlike
   `get-stored-hashes` this does not reconstruct the whole {file -> sha} map:
   callers that only need to know WHERE a scope lives pay for `:limit` entries,
   not for all of them. Returns [] on miss."
  ([project-id] (indexed-file-paths project-id {}))
  ([project-id {:keys [limit] :or {limit 8}}]
   (let [paths (fn [hash-tag]
                 (into [] (keep scan/entry-file-path)
                       (query-memory ["carto" hash-tag] project-id
                                     :limit limit :universe? false)))]
     (or (seq (paths tags/perfile-hash-tag))
         (seq (paths tags/polyglot-hash-tag))
         []))))

;; =============================================================================
;; Stale Detection
;; =============================================================================

(defn- resolve-scope-dir
  "Scope -> absolute dir: literal abs path or HCR project-id. nil otherwise.

   Delegates the project-id case to `config/scope->project-dir`, which owns
   the refresh-and-retry against a cold project tree. A bare
   `query-project-by-id` answers nil for an id the tree has not indexed YET,
   and nil here becomes `:added-detection :roots-unresolved` - so the weaker
   resolver silently disables added-file detection for the whole scope.

   `scope->project-dir` falls back to a `<hive-root>/<id>` GUESS when it
   cannot resolve, so the returned path is accepted only once it is confirmed
   to be an existing directory."
  [scope]
  (letfn [(existing-dir [s]
            (when (string? s)
              (let [f (java.io.File. ^String s)]
                (when (and (.isAbsolute f) (.exists f) (.isDirectory f))
                  s))))]
    (or (existing-dir scope)
        (when-let [f (resolve-fn 'hive-carto.cartography.config/scope->project-dir)]
          (rescue nil (existing-dir (f scope))))
        (when-let [q (resolve-fn 'hive-mcp.project.tree/query-project-by-id)]
          (rescue nil (existing-dir (:project/path (q scope))))))))

(defn- source-roots
  "deps.edn source roots if present, else default roots that exist on disk."
  [scope-dir]
  (rescue nil
    (->> (file-ops/discover-source-roots scope-dir)
         (map #(.getAbsolutePath (java.io.File. ^String scope-dir ^String %)))
         (filter #(.isDirectory (java.io.File. ^String %)))
         seq)))

(defn- walk-source-files
  "Set of abs tracked-source paths under roots, excluding nested git roots."
  [roots]
  (into #{}
        (mapcat (fn [root]
                  (discovery/scope-files-or-unmasked root (into #{}
                          (comp (filter (fn [^java.io.File f]
                                          (and (.isFile f)
                                               (ext/tracked-source-ext? (.getName f)))))
                                (map (fn [^java.io.File f] (.getAbsolutePath f))))
                          (file-seq (java.io.File. ^String root))))))
        roots))

(defn- clojure-walk
  "Default `:walk-fn` — the Clojure tier's added-file detector.

   Signature is (fn [scope stored-paths] -> #{abs-path} | nil); nil means
   `not computed`, which `query-stale` reports as `:added-detection
   :roots-unresolved` rather than as `no additions`. `stored-paths` is unused
   here because the Clojure tier knows its own extensions statically — the
   polyglot tier does not, and calibrates its walk from what it already
   tracks."
  [scope _stored-paths]
  (when-let [roots (some-> scope resolve-scope-dir source-roots)]
    (walk-source-files roots)))

(defn query-stale
  "Compare stored hashes vs disk AND walk source roots for newly-added files.
   Returns {:stale-files [{:file str :change :modified|:deleted|:added}]
            :stored-hashes {file -> hash}
            :total-tracked int
            :inherited-tracked int
            :changed-count int
            :added-detection :ok | :roots-unresolved | :no-baseline
            :foreign-files [path ...]}.

   :added is symmetric to :deleted — filesystem-set MINUS stored-hash keys.
   Roots resolve from the scope's deps.edn :paths (or `src/` fallback),
   NOT cwd, so detection works when scope ≠ caller cwd. handle-sync's
   `(not= :deleted)` filter already forwards :added to scan-files!.

   :added-detection is the honesty flag, and :ok is its ONLY trustworthy
   value — callers MUST allowlist it, never denylist the known-bad ones.
   Two distinct ways the answer is unknown rather than clean:

     :roots-unresolved — the source roots could not be resolved (cold
       project-tree cache, scope with no deps.edn, transient failure), so
       the walk was skipped and :added was NOT COMPUTED.

   UNIVERSE
   --------
   A stored hash whose file lies under the scope root but outside the scope
   universe (`discovery/scope-files`: a nested worktree or repository, a
   git-ignored tree, a removed checkout under an ignored directory) is never
   compared: such a file is not this scope's to report stale. It is returned
   under `:foreign-files` instead, the input a sync reaps
   (`universe/reap-foreign-files!`).

   WORKTREE
   --------
   For a linked worktree scope (`:worktree-fn`, dir -> {:main-dir
   :worktree-dir} | nil, default `config/worktree-of-path`) the parent rows
   it inherits are rebased to the worktree's paths
   (`inherited-hashes/split`). A worktree file is :modified only when its
   hash differs from the row it inherits, and :added only when neither the
   worktree nor the parent tracks it; an inherited row whose worktree copy
   is absent is not stale. `:stored-hashes` holds the worktree's own rows
   only; `:total-tracked` counts own plus inherited, `:inherited-tracked`
   the inherited.

   TIERING
   -------
   `:hash-tag` picks which hash namespace to compare (default the Clojure
   tier) and `:walk-fn` picks how added files are discovered for it, as
   (fn [scope stored-paths] -> #{abs-path} | nil). One staleness algorithm
   serves every engine; only these two seams differ. Returning nil from
   `:walk-fn` is the honest answer for `could not compute`, and lands as
   `:added-detection :roots-unresolved`.

   COST SEAMS
   ----------
   `:hash-fn` (fn [path] -> sha|nil, default `scan/file-content-hash`) and
   `:stored-hashes-fn` (fn [{:scope :hash-tag}] -> {path sha}, default
   `get-stored-hashes`) let a caller that asks this question on every read
   substitute cheaper equivalents, such as the stat-filtered hash and the
   stored-hash snapshot in `staleness.stat-cache`. Both defaults are the
   exact, uncached computation.

     :no-baseline — stored-hashes is empty, so NOTHING is computed: a file
       is classified :deleted only when it is already a tracked key, and the
       fs walk runs only in the tracked branch. :changed-count 0 here means
       nothing is known, not that nothing changed.

   Both were once reported identically to a genuinely clean scope, so callers
   that gate work on nothing-changed (baseline/classify → :warm-fresh, `carto
   auto`'s no-op, the scan delta gate, handle-sync's :no-changes) would skip
   a scope that was in fact stale."
  [{:keys [scope hash-tag walk-fn hash-fn stored-hashes-fn worktree-fn]}]
  (let [raw-hashes    ((or stored-hashes-fn get-stored-hashes)
                       {:scope scope :hash-tag hash-tag})
        scope-dir     (resolve-scope-dir scope)
        owned         (when (and scope-dir (seq raw-hashes))
                        (discovery/scope-files-or-unmasked scope-dir (keys raw-hashes)))
        foreign       (if owned
                        (discovery/foreign-paths scope-dir (keys raw-hashes) owned)
                        [])
        ;; A row whose path lies outside the scope root (and outside the main
        ;; checkout a worktree inherits from) belongs to another checkout: it
        ;; is never tracked here, and is reported so a sync retracts it.
        outside       (when (and scope-dir (seq raw-hashes))
                        (discovery/outside-root-paths
                         scope-dir
                         (:main-dir (rescue nil ((or worktree-fn config/worktree-of-path) scope-dir)))
                         (keys raw-hashes)))
        tracked       (apply dissoc raw-hashes (concat foreign outside))
        {stored-hashes :own inherited :inherited}
        (if (seq tracked)
          (inherited-hashes/split (or worktree-fn config/worktree-of-path) scope-dir tracked)
          {:own tracked :inherited {}})
        walk-fn       (or walk-fn clojure-walk)
        hash-fn       (or hash-fn scan/file-content-hash)]
    (if (seq tracked)
      (let [mod+del (reduce-kv
                     (fn [acc file-path stored-hash]
                       (admission/check-cancelled!)
                       (let [current (hash-fn file-path)]
                         (cond
                           (nil? current)            (conj acc {:file file-path :change :deleted})
                           (not= stored-hash current) (conj acc {:file file-path :change :modified})
                           :else acc)))
                     []
                     stored-hashes)
            known   (into (set (keys stored-hashes)) (keys inherited))
            fs-set  (walk-fn scope known)
            added   (when fs-set
                      (->> (remove known fs-set)
                           (mapv (fn [f] {:file f :change :added}))))
            changes (vec (concat mod+del (inherited-hashes/inherited-stale (fn [p] (admission/check-cancelled!) (hash-fn p)) inherited) added))]
        {:stale-files       changes
         :stored-hashes     stored-hashes
         :total-tracked     (count known)
         :inherited-tracked (count inherited)
         :changed-count     (count changes)
         :added-detection   (if fs-set :ok :roots-unresolved)
         :foreign-files     foreign
         :outside-files     (vec outside)})
      {:stale-files     []
       :stored-hashes   {}
       :total-tracked   0
       :changed-count   0
       :added-detection :no-baseline
       :foreign-files   foreign
       :outside-files   (vec outside)
       :message         "No cartography hashes found. Run `carto scan` first."})))
