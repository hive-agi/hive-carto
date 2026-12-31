;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.polyglot.index
  "Boundary: put a PolyglotScan into carto's store.

   `index-scan!` is DIP'd exactly like `scan.loop/scan-project-core*` — entries
   in through an injected `embed-fn`, edges out through an injected
   `write-edges-fn` — so the whole index path runs without a store.

   Edges can only be built AFTER the embed: an EdgeMap addresses entry ids, and
   those ids are what `embed-fn` returns. An edge whose endpoint was not
   indexed is dropped and counted, never written dangling.

   The reap runs AFTER the embed and only for a NON-DEGRADED scan
   (`(and (some? provider) (seq entries))`). A refused reap reports its
   `:reason` rather than the zero an empty sweep would report.

   Rationale: an earlier design decision."
  (:require [malli.core :as m]
            [hive-dsl.result :as r]
            [hive-carto.cartography.reconcile.edges :as reconcile-edges]
            [hive-carto.cartography.reconcile.entries :as reconcile-entries]
            [hive-carto.cartography.members :as members]
            [hive-carto.cartography.scan.polyglot.cbm :as cbm]
            [hive-carto.cartography.scan.tags :as tags]
            [hive-carto.cartography.scan.polyglot.pipeline :as pipeline]
            [hive-carto.cartography.scan.polyglot.promote :as promote]
            [hive-carto.cartography.scan.polyglot.schema :as schema]
            [hive-carto.cartography.scan.polyglot.timing :as timing]
            [hive-carto.cartography.scan.discovery :as discovery]
            [hive-carto.cartography.scan.polyglot.cbm-session :as cbm-session]
            [hive-carto.cartography.scan.polyglot.cbm-pool :as cbm-pool]))

(defn- scan-var
  "Resolve one of `cartography.scan`'s private store seams at call time.
   They are private and pinned at that FQN (scan-edges-trifecta-test rebinds
   them there), so they are reached by resolution, not by :refer."
  [sym]
  (requiring-resolve (symbol "hive-carto.cartography.scan" (name sym))))

(defn- baseline-var
  "Resolve a `baseline.polyglot` walk seam at call time. Resolution rather
   than `:require` because that namespace reaches `cartography.scan` through
   `cartography.query`, and this one is loaded from the scan side."
  [sym]
  (requiring-resolve (symbol "hive-carto.cartography.baseline.polyglot" (name sym))))

(def timing-key->phase
  "Timing key -> the scan-progress phase it reports under.

   ONE progress vocabulary for both tiers. A timing key with no mapping
   reports nothing rather than inventing a phase name. Several keys map to
   `:hashes`: the three hash passes are one phase to a watcher and three
   numbers to someone attributing cost."
  {:index-ms        :engine-index
   :nodes-ms        :engine-nodes
   :edges-ms        :engine-edges
   :embed-ms        :index
   :edge-write-ms   :kg
   :reap-ms         :reap
   :outline-hash-ms :hashes
   :barren-hash-ms  :hashes
   :hash-ms         :hashes})

(defn phase-reporter
  "Answer a `(fn [timing-key])` that advances `project-id`'s scan-progress
   slot, or nil when there is no project to report against.

   This is the projection between two vocabularies that must not drift: the
   timing keys name where the COST went, the progress phases name where the
   scan IS. A timing key with no mapping reports nothing rather than inventing
   a phase name the status renderer has never heard of."
  [project-id]
  (when (string? project-id)
    (fn [timing-key]
      (when-let [phase (timing-key->phase timing-key)]
        (when-let [f (scan-var 'set-phase!)]
          (f project-id phase))))))

(def hash-opts
  "Tier selector for the polyglot hash namespace. `:id-prefix` differs from
   the Clojure tier's so a file both tiers happen to index lands on two
   distinct canonical ids instead of one row overwriting the other.
   `:migrate-legacy?` is false: this tier post-dates the legacy blob layout,
   so consulting it could only mix Clojure paths into a polyglot answer."
  {:hash-tag        tags/polyglot-hash-tag
   :id-prefix       "::polyglot-file-hash::"
   :migrate-legacy? false})

(defn absolutize
  "Provider path -> absolute path, resolved against `root`.

   Providers report paths relative to the project they were pointed at. The
   staleness walk in `baseline.polyglot` reports absolute paths, so a baseline
   tracked under relative keys can never match it — see `promote/outline-hashes`.
   An already-absolute path, or a nil root, passes through unchanged."
  [root path]
  (cond
    (not (string? path))                          nil
    (.isAbsolute (java.io.File. ^String path))    path
    (not (string? root))                          path
    :else (.getAbsolutePath (java.io.File. ^String root ^String path))))

(defn tracked-universe
  "The default scope universe for `pipeline/select-universe`: of `files`
   (root-relative or absolute, as a provider reports them), the members git
   does not ignore and that lie outside a nested `.git` boundary. The same
   decision scan discovery and staleness make (`discovery/scope-files`).

   An oracle that cannot answer admits every file, the scan-discovery
   direction: a scope that is not a repository indexes as it always did."
  [root files]
  (let [by-abs (into {} (keep (fn [f] (when-let [a (absolutize root f)] [a f]))) files)]
    (into #{} (keep by-abs) (discovery/scope-files-or-unmasked root (keys by-abs)))))

(defn default-deps
  "Wiring for a real scope: carto's own batch-index, edge-write, hash-persist
   and reap seams.

   `:path-fn` is where provider paths become absolute; it lives at the
   boundary because absolutizing needs the project root AND a host
   filesystem, and `promote` is host-free `.cljc`. Two-arg arity keeps the
   previous callers working.

   `:walk-fn` runs the SAME walk `baseline.polyglot` will run next pass,
   calibrated off the paths this scan tracked. Without a `project-dir` it
   answers nil.

   `:reap-fn` retracts the superseded snippet rows, then the cartography
   edges incident on the ids that retraction returned.

   `:member-reap-fn` moves out the rows of files that now belong to a nested
   member project (`scan/reap-member-files!`, copy-then-deconfigure). Without
   a `project-dir` there is no tree to find members in, and it is omitted."
  ([project-id] (default-deps project-id nil))
  ([project-id project-dir]
   {:embed-fn        (fn [entries] ((scan-var 'batch-add-memory-entries!) entries project-id))
    :write-edges-fn  (fn [edges] ((scan-var 'stream-edges!) edges project-id))
    :hash-fn         (let [roots (delay (when (string? project-dir)
                                              (members/member-roots project-dir)))]
                       (fn [file-hashes]
                         ((scan-var 'store-hashes!) file-hashes project-id
                          (cond-> hash-opts
                            (seq @roots)
                            (assoc :disowned?
                                   #(boolean (seq (members/resident-paths @roots [%]))))))))
    :path-fn         (fn [path] (absolutize project-dir path))
    :content-hash-fn (fn [path] ((scan-var 'file-content-hash) path))
    :walk-fn         (fn [tracked-paths]
                       (when (string? project-dir)
                         ((baseline-var 'walk-exts)
                          project-dir
                          ((baseline-var 'calibrated-exts) tracked-paths))))
    :reap-fn         (fn [ns->keep]
                       (let [snippets (reconcile-entries/retract-stale-by-ns! project-id ns->keep)
                             ids      (seq (:retracted-ids snippets))
                             edges    (when ids
                                        (reconcile-edges/retract-node-edges!
                                         project-id (vec ids)))]
                         (cond-> {:retracted (or (:retracted snippets) 0)}
                           (:reason snippets) (assoc :reason (:reason snippets))
                           edges              (assoc :edges-retracted
                                                     (or (:retracted edges) 0)))))
    :member-reap-fn  (when (string? project-dir)
                       (fn [] ((scan-var 'reap-member-files!) project-id project-dir)))
    :progress-fn     (phase-reporter project-id)}))

(defn index-scan!
  "PolyglotScan -> a scan report. Effects only through `deps`.

   deps:
     :embed-fn        (fn [{qn -> entry}] -> {qn -> entry-id})
     :write-edges-fn  (fn [edge-seq] -> {:committed n :requested n})
     :hash-fn         (fn [{path -> sha}] -> summary)  OPTIONAL
     :content-hash-fn (fn [path] -> sha | nil)         OPTIONAL
     :path-fn         (fn [provider-path] -> tracked-path) OPTIONAL, defaults
                      to identity; `default-deps` supplies `absolutize`
     :walk-fn         (fn [tracked-paths] -> coll of walked path) OPTIONAL
     :reap-fn         (fn [ReapSpec] -> ReapSummary) OPTIONAL; omitted, the
                      pass is append-only
     :progress-fn     (fn [phase-kw] -> any) OPTIONAL; called as each phase is
                      ENTERED

   The hash pass records two disjoint sets: OUTLINED files are what the
   provider returned, BARREN files are what `walk-fn` offers that it did not.
   Omit `:walk-fn` and the pass reduces to the outlined set. Without the hash
   pass the next `auto` re-runs the engine over the whole scope.

   The reap pass is asked to KEEP this scan's qns, scoped to this scan's
   files, and runs only for a scan that produced a provider and entries.

   Each store-side phase is timed into `:timings`, merged over whatever the
   scan already measured.

   `:status`/`:reason` are carried through from the scan (the pipeline stamped
   them), so a `:crashed` read stays a first-class status the result shaper
   reads. A scan lacking a status — a hand-built one — defaults to `:ok` when
   it produced forms and `:absent` otherwise; `:crashed` is never INFERRED,
   only carried, so an empty report is never mistaken for a crash.

   Output {:provider :status :reason :files :forms :entries :edges-collected
           :edges-committed :edges-requested :edges-dropped :files-hashed
           :files-barren :hash-summary :reap-summary :timings :languages
           :warnings}."
  [{:keys [embed-fn write-edges-fn hash-fn content-hash-fn path-fn walk-fn
           reap-fn progress-fn]}
   {:keys [provider entries edges outlines languages warnings timings status reason]}]
  (let [elapsed      (atom {})
        record       (fn [k thunk] (timing/record! elapsed k progress-fn thunk))
        qn->id       (if (seq entries)
                       (or (record :embed-ms #(embed-fn entries)) {})
                       {})
        carto-edges  (promote/lang-edges->carto-edges (or provider :polyglot) qn->id edges)
        write        (if (seq carto-edges)
                       (or (record :edge-write-ms #(write-edges-fn carto-edges)) {})
                       {:committed 0 :requested 0})
        reapable?    (and (some? provider) (seq entries))
        reap         (cond
                       (nil? reap-fn) {:retracted 0 :reason :no-reap-seam}
                       (not reapable?) {:retracted 0 :reason :scan-degraded}
                       :else (or (record :reap-ms
                                         #(r/rescue-log "carto/polyglot reap" nil
                                            (reap-fn (promote/outlines->reap-spec outlines))))
                                 {:retracted 0 :reason :reap-failed}))
        outlined     (record :outline-hash-ms
                             #(promote/outline-hashes (or path-fn identity)
                                                      content-hash-fn outlines))
        barren       (if (and walk-fn (seq outlined))
                       (record :barren-hash-ms
                               #(promote/barren-hashes content-hash-fn
                                                       (walk-fn (keys outlined))
                                                       (keys outlined)))
                       {})
        hashes       (merge outlined barren)
        hash-summary (when (and hash-fn (seq hashes))
                       (record :hash-ms #(hash-fn hashes)))
        forms        (reduce + 0 (map (comp count :forms) outlines))]
    {:provider        provider
     :status          (or status (if (pos? (long forms)) :ok :absent))
     :reason          reason
     :files           (count outlines)
     :forms           forms
     :entries         (count qn->id)
     :edges-collected (count carto-edges)
     :edges-committed (get write :committed 0)
     :edges-requested (get write :requested (count carto-edges))
     :edges-dropped   (- (count edges) (count carto-edges))
     :files-hashed    (count hashes)
     :files-barren    (count barren)
     :hash-summary    (select-keys (or hash-summary {}) [:added :updated :deleted :preserved :disowned])
     :reap-summary    reap
     :timings         (merge (or timings {}) @elapsed)
     :languages       (or languages #{})
     :warnings        (vec warnings)}))

(defn- sum-maps
  "Merge maps, adding numeric values and keeping the first non-numeric one."
  [maps]
  (apply merge-with (fn [a b] (if (and (number? a) (number? b)) (+ a b) a)) {} maps))

(defn provider-status-row
  "One report -> its `{:provider :status :forms :reason}` row. Pure.

   Trusts the report's own `:status` (the pipeline stamped it) and DEFAULTS
   only when absent: a form-bearing report is `:ok`, an empty one `:absent`.
   `:crashed` is never inferred here — a crash always arrives carrying its own
   `:status :crashed`, so an empty or number-less report is `:absent`, never
   mistaken for a provider that could-not-look."
  [{:keys [provider status forms reason]}]
  {:provider provider
   :status   (or status (if (pos? (long (or forms 0))) :ok :absent))
   :forms    (long (or forms 0))
   :reason   reason})

(defn provider-status-rows
  "The per-provider rows for a report: its own `:provider-status` when a fold
   stamped one, else the single row derived from the report itself. Pure."
  [report]
  (or (:provider-status report)
      [(provider-status-row report)]))

(defn aggregate-status
  "Fold provider-status rows to ONE status, worst-first over
   `provider-statuses`: any `:crashed` dominates, then `:refused`, then `:ok`,
   and `:absent` only when nothing else was seen. Pure."
  [rows]
  (let [ss (into #{} (map :status) rows)]
    (cond
      (contains? ss :crashed) :crashed
      (contains? ss :refused) :refused
      (contains? ss :ok)      :ok
      :else                   :absent)))

(defn crashed-providers
  "The `:crashed` rows of a report (via `provider-status-rows`). Pure. Empty
   when nothing crashed — the discriminator the result shaper reads to decide
   whether the scan could-not-look at some language."
  [report]
  (filterv #(= :crashed (:status %)) (provider-status-rows report)))

(defn merge-reports
  "Fold per-analyzer reports into one PolyglotReport. Pure.

   Counts sum, sets union, warnings concatenate and timings sum per key.
   `:provider` is the first that answered, since the schema names one, and
   `:providers` names them all; `:reports` keeps each analyzer's own numbers
   so a fold never hides which tier did what.

   `:provider-status` is the per-provider ROW vector and `:status` the
   worst-first aggregate over it, so a fold of `[crashed ok]` reports as
   `:crashed` at the top while every tier's own outcome stays readable — the
   fold must not let a healthy tier mask a crashed one."
  [reports]
  (let [sum   (fn [k] (reduce + 0 (keep k reports)))
        reaps (keep :reap-summary reports)
        rows  (mapv provider-status-row reports)]
    (cond-> {:provider        (some :provider reports)
             :providers       (mapv :provider reports)
             :provider-status rows
             :status          (aggregate-status rows)
             :reports         (vec reports)
             :files           (sum :files)
             :forms           (sum :forms)
             :entries         (sum :entries)
             :edges-collected (sum :edges-collected)
             :edges-committed (sum :edges-committed)
             :edges-requested (sum :edges-requested)
             :edges-dropped   (sum :edges-dropped)
             :files-hashed    (sum :files-hashed)
             :files-barren    (sum :files-barren)
             :hash-summary    (sum-maps (keep :hash-summary reports))
             :timings         (sum-maps (keep :timings reports))
             :languages       (into #{} (mapcat :languages) reports)
             :warnings        (into [] (mapcat :warnings) reports)}
      (seq reaps)
      (assoc :reap-summary
             (cond-> {:retracted (reduce + 0 (keep :retracted reaps))}
               (some :edges-retracted reaps)
               (assoc :edges-retracted (reduce + 0 (keep :edges-retracted reaps))))))))

(defn scan-polyglot!
  "Boundary: index one project's non-Clojure sources into carto.

   Input {:project-id str :project-dir str
          :analyzers [IPolyglotAnalyzer]? :analyzer IPolyglotAnalyzer?
          :deps map? :opts map?}
   Output the `index-scan!` report. A provider failure degrades to a zero
   report carrying the reason; it never throws.

   `:analyzers` runs each analyzer in turn over the same project. Each one
   embeds and reaps ONLY the namespaces it outlined, so a native language
   tier and the generic engine can share a scope without sweeping each
   other's rows, and the report is the fold of their reports. `:analyzer` is
   the single-analyzer spelling; absent both, the engine runs alone over one
   held session (`cbm-session`), which this frame opens and releases.

   `:total-ms` is stamped here because this is the only frame that spans both
   halves — the provider reads and the store writes.

   The deps' `:progress-fn` is threaded into the ANALYZE opts too, so the
   provider reads report under the same reporter as the store writes. Without
   that the trace would go dark for exactly the phases that take longest.

   MEMBER BOUNDS. A nested directory declaring its own project
   (`members/member-roots`) is another scope. Its files are dropped before
   promotion, so a workspace never mints a member's qn, and after a FULL scan
   the rows it already holds for member files are moved out through
   `:member-reap-fn` — only those the member's own scope already indexes
   (copy-then-deconfigure). `:member-roots` in `opts` overrides the walk.
   The report carries `:member-roots` and `:member-reap`.

   SCOPE UNIVERSE. A language tier reads its module through its own build,
   which resolves vendored trees the repository git-ignores. Every outline is
   therefore admitted by `tracked-universe` BEFORE it is embedded, unless
   `:universe-fn` in `opts` names another one (nil admits everything)."
  [{:keys [project-id project-dir analyzer analyzers deps opts]}]
  (let [t0      (System/nanoTime)
        owned   (when-not (or (seq analyzers) analyzer)
                  (cbm-pool/make-pooled-analyzer))
        as      (or (seq analyzers) [(or analyzer owned)])
        roots   (if (contains? opts :member-roots)
                  (vec (:member-roots opts))
                  (when (string? project-dir) (members/member-roots project-dir)))
        opts    (cond-> (assoc opts :member-roots roots)
                  (not (contains? opts :universe-fn)) (assoc :universe-fn tracked-universe))
        ;; `:only-files` in opts (a worktree's delta, or the one file a write
        ;; touched) restricts what is STORED. The barren walk is then dropped:
        ;; it would hash every unrestricted file as "seen with no forms",
        ;; which for a delta scan is the whole tree the parent already indexes.
        deps    (or deps
                    (cond-> (default-deps project-id project-dir)
                      (some? (:only-files opts)) (assoc :walk-fn nil)))
        ;; No :name — the engine handle is DERIVED from project-dir by the
        ;; provider (cbm/engine-project-name). Passing project-id here is what
        ;; gave two sibling clones under one ancestor a single engine handle,
        ;; so the second scan overwrote the first's engine index.
        run     (fn [a]
                  (index-scan! deps
                               (pipeline/->scan
                                (pipeline/analyze-project!
                                 a project-dir
                                 (merge {:progress-fn (:progress-fn deps)} opts)))))
        reports (try (mapv run as)
                     (finally (cbm-session/release! owned)))
        report  (if (= 1 (count reports)) (first reports) (merge-reports reports))
        ;; A delta scan (:only-files) never judged the rest of the tree, so it
        ;; has no standing to move anything out of it.
        m-reap  (when-let [f (and (nil? (:only-files opts)) (:member-reap-fn deps))]
                  (r/rescue-log "carto/polyglot member reap" nil (f)))]
    (cond-> (assoc report :timings
                   (assoc (:timings report) :total-ms (timing/ms-since t0)))
      (seq roots) (assoc :member-roots (mapv #(if (map? %) (:project-id %) (str %)) roots))
      m-reap      (assoc :member-reap m-reap))))

;; =============================================================================
;; Contracts (malli)
;; =============================================================================

(m/=> default-deps
      [:function
       [:=> [:cat :string] schema/IndexDeps]
       [:=> [:cat :string [:maybe :string]] schema/IndexDeps]])

(m/=> index-scan!
      [:=> [:cat schema/IndexDeps schema/PolyglotScan] schema/PolyglotReport])

(m/=> scan-polyglot! [:=> [:cat schema/ScanRequest] schema/PolyglotReport])

(m/=> scan-var [:=> [:cat :symbol] [:maybe ifn?]])

(m/=> phase-reporter [:=> [:cat [:maybe :string]] [:maybe ifn?]])

(m/=> absolutize [:=> [:cat [:maybe :string] :any] [:maybe :string]])
