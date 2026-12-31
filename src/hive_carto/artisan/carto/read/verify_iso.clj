;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.read.verify-iso
  "verify-isomorphism: post-refactor call-graph integrity check.

   Triggers incremental rescan of changed files, compares supplied
   pre-refactor edge set vs rebuilt post-refactor graph, surfaces faults
   (broken-edge / missing-require / orphaned-reexport / new-edge) via the
   closed IsoFault ADT.

   Three outcomes are NOT defects in the edited code, and none of them may be
   read as a clean graph:

   - :iso/index-not-refreshed — the rescan of the changed files was requested
     and did not run clean, so the 'post' graph is still the pre-refactor
     index and no comparison happened at all.
   - :iso/pre-graph-unavailable — the pre-refactor baseline was EMPTY under
     branch mode; the diff is unprovable, so the run gates on the
     baseline-free checks (broken-edge + missing-require) alone.
   - :iso/baseline-incomplete — the baseline was PARTIAL: some anchors held no
     KG entry before the rescan, so an added edge leaving them cannot be
     proven new (it may always have existed and simply never been indexed).

   ROP: {:ok {:isomorphic? true}} or {:err {:isomorphic? false ...}}; the three
   outcomes above are :err values carrying :isomorphic? :unverified."
  (:require [clojure.set :as set]
            [clojure.string :as str]
            [hive-dsl.adt :refer [defadt]]
            [hive-carto.cartography.config :as carto-config]
            [hive-carto.carto-editing.config :as carto-editing-config]
            [hive-carto.artisan.carto.read.resolve :as resolve]
            [hive-carto.artisan.carto.read.edge-helpers :as edges]
            [hive-carto.artisan.carto.read.cut-edges :as cut-edges]
            [hive-system.fs.core :as hfs]
            [hive-weave.pool :as wpool]
            [hive-dsl.result :as r :refer [rescue]]
            [hive-spi.log.ports :as log]
            [hive-carto.structural :as structural]
            [hive-shape.fs.ops :as file-ops]
            [hive-shape.parse.auto-refer :as auto-refer]))

(declare iso-fault)

(defadt IsoFault
  "Conformal-mapping fault: a single call-graph defect found while comparing
   a pre-refactor edge snapshot with the post-refactor rebuilt graph. Closed
   sum type — any new variant additions ripple to `adt-case` consumers via
   compile-time exhaustiveness checks.

   `:iso/pre-graph-unavailable` is NOT a defect in the edited code: it states
   that the pre-refactor baseline for `:qns` was empty, so the pre-vs-post
   diff (`:iso/new-edge`, `:iso/orphaned-reexport`) is unprovable. `:qns` are
   the anchor qns whose baseline is missing; `:reason` says why."
  [:iso/broken-edge           {:caller string? :callee string? :reason keyword?}]
  [:iso/missing-require       {:ns     string? :needs  string?}]
  [:iso/orphaned-reexport     {:qn     string?}]
  [:iso/new-edge              {:caller string? :callee string?}]
  [:iso/pre-graph-unavailable {:qns    vector? :reason keyword?}])

(defn- rescan-changed-files!
  "Trigger an incremental rescan via `cartography.scan/scan-files!` for
   `changed-files` under `project-id`. Side-effect boundary — every other
   verify-isomorphism helper is pure.

   Returns a REPORT map, never nil:
     {:status :not-requested}                    no files named, nothing to do
     {:status :ok ...}                           scan ran and reported no errors
     {:status :unavailable :reason kw ...}       scan entry point unresolvable
     {:status :failed :reason kw ...}            scan threw, reported :errors,
                                                 indexed nothing, or returned an
                                                 unrecognised value

   Contract: only `:ok` and `:not-requested` mean the KG that is read next
   describes the CURRENT files. Every other status means the index was NOT
   refreshed — the edges read afterwards are still the pre-refactor ones, so a
   pre-vs-post diff over them is vacuous and MUST NOT read as a clean graph.
   An unrecognised return value is a failure, never a pass.

   An `:ok` report also carries the scan's `:needs-rescan` and
   `:collect-errors` when present, so a caller that wants to treat this rescan
   as a full KG re-projection can judge it with `reprojection/succeeded?`.

   A scan that reports ZERO snippets for files it was handed indexed nothing:
   discovery attributed none of them, so the edge sweep retracted nothing and
   the 'post' graph is still the 'pre' graph. That is `:zero-work-rescan` — a
   failure wearing a success's shape, and the reason a stale edge can outlive
   the rescan that was supposed to clear it."
  [changed-files project-id]
  (let [files (vec changed-files)]
    (cond
      (empty? files)
      {:status :not-requested}

      :else
      (if-let [rescan! (resolve/try-resolve 'hive-carto.cartography.scan/scan-files!)]
        (try
          (let [res      (rescan! {:scope project-id :files files})
                errs     (when (map? res) (seq (:errors res)))
                snippets (when (map? res) (:snippets res))
                updated  (when (map? res) (:updated-files res))]
            (cond
              (not (map? res))
              {:status      :failed
               :reason      :unrecognized-scan-result
               :files       (count files)
               :result-type (str (type res))}

              errs
              {:status :failed
               :reason :scan-errors
               :files  (count files)
               :errors (mapv str errs)}

              (and (number? snippets) (zero? snippets) (not (pos? (or updated 0))))
              {:status        :failed
               :reason        :zero-work-rescan
               :files         (count files)
               :updated-files updated
               :snippets      snippets}

              :else
              (cond-> {:status        :ok
                       :files         (count files)
                       :updated-files updated
                       :edges         (:edges res)
                       :snippets      snippets}
                (:needs-rescan res)         (assoc :needs-rescan true)
                (seq (:collect-errors res)) (assoc :collect-errors
                                                   (mapv str (:collect-errors res))))))
          (catch Exception e
            (log/warn "verify-isomorphism rescan FAILED — index NOT refreshed:"
                      (ex-message e))
            {:status  :failed
             :reason  :scan-threw
             :files   (count files)
             :message (ex-message e)}))
        {:status :unavailable
         :reason :scan-entry-point-unresolved
         :files  (count files)}))))

(defn- rescan-report!
  "Rescan disposition for one verify run.

   `skip?` is `:skip-rescan?` — the caller's explicit, documented opt-out (they
   rescanned already, or the KG is stubbed). It is recorded as
   `:skipped-by-caller` and honored, but never silently spelled the same way as
   a rescan this run actually performed."
  [changed-files project-id skip?]
  (cond
    (empty? (vec changed-files)) {:status :not-requested}
    skip?                        {:status :skipped-by-caller
                                  :files  (count changed-files)}
    :else                        (rescan-changed-files! changed-files project-id)))

(defn- index-refreshed?
  "True ONLY for a rescan disposition under which the KG read next is
   admissible as the post-refactor graph:

     :ok                — this run rescanned the changed files, cleanly
     :not-requested     — no file changed, so the stored index is still current
     :skipped-by-caller — explicit `:skip-rescan?` opt-out

   `:failed`, `:unavailable` and any unrecognised status are FALSE. Under those
   the rescan did not happen: post-pairs would equal pre-pairs and the diff
   would certify a graph it never looked at. Unknown is the strict branch."
  [report]
  (contains? #{:ok :not-requested :skipped-by-caller} (:status report)))

(defn- rescan-warning
  "Human-readable reason a verify run refused to diff: the index was never
   refreshed for the files the caller said it changed."
  [report n-files]
  (str "rescan of " n-files " changed file(s) did not run ("
       (name (or (:status report) :unknown))
       (when-let [why (:reason report)] (str "/" (name why)))
       "): the graph read here is still the PRE-refactor index, so no "
       "pre-vs-post comparison was made — the run proves nothing"))

(defn- unindexed-anchors
  "Anchor qns the PRE-tx KG holds NO entry for. MUST be computed BEFORE the
   rescan — afterwards every changed file is indexed and the distinction is
   gone.

   Such an anchor has no baseline at all: its pre-refactor call edges were
   never recorded, so an edge leaving it that shows up in the post graph looks
   new whether or not it is. Returns a set of qn strings."
  [qns project-id]
  (into #{}
        (remove (fn [qn] (some? (resolve/resolve-qn-raw qn project-id))))
        qns))

(defn- split-new-edges
  "Partition `:iso/new-edge` faults by whether the index can PROVE them new.

   A fault whose `:caller` is in `unindexed-qns` is UNPROVABLE: the caller had
   no pre-tx baseline, so the edge may have existed in the source all along and
   merely never been indexed. It is never charged as a defect — and never
   dropped either, since an unprovable addition is still not a verified one.

   Returns {:provable [fault...] :unprovable [fault...]}. With an empty
   `unindexed-qns` (the healthy index) `:unprovable` is empty and every fault
   stays provable, exactly as before."
  [new-faults unindexed-qns]
  {:provable   (into [] (remove #(contains? unindexed-qns (:caller %))) new-faults)
   :unprovable (into [] (filter #(contains? unindexed-qns (:caller %))) new-faults)})

(defn- normalize-edge
  "Coerce an edge-like map to `{:from qn :to qn}` using either the
   `{:from :to}` pair or the `{:caller :callee}` synonym. Drops edges
   with blank endpoints. Returns nil on malformed input."
  [e]
  (let [f (or (:from e) (:caller e))
        t (or (:to   e) (:callee e))]
    (when (and (string? f) (string? t)
               (not (str/blank? f)) (not (str/blank? t)))
      [f t])))

(defn- edge-seq->set
  "Normalize a seq of edge maps to a set of `[from-qn to-qn]` pairs."
  [edges]
  (into #{} (keep normalize-edge) edges))

(defn- allowed-edge-set
  "Normalize caller-declared new edges. Accepts the same edge shapes as
   :pre-graph (`{:from :to}` or `{:caller :callee}`) plus `[from to]`
   pairs. Malformed entries are ignored; verifier still checks every
   undeclared new edge."
  [edges]
  (into #{}
        (keep (fn [e]
                (cond
                  (map? e) (normalize-edge e)
                  (and (vector? e) (= 2 (count e)))
                  (normalize-edge {:from (first e) :to (second e)})
                  :else nil)))
        edges))

(defn- allowed-missing-set
  "Normalize caller-declared missing-require waivers. Accepts
   [{:ns \"caller.ns\" :needs \"callee.ns\"} ...] or [caller-ns callee-ns]
   pairs. Returns #{[caller-ns callee-ns] ...} of string pairs. Malformed
   entries are ignored; verifier still flags every unwaived missing require."
  [entries]
  (into #{}
        (keep (fn [e]
                (cond
                  (map? e)
                  (let [ns' (some-> (:ns e) str)
                        nd  (some-> (:needs e) str)]
                    (when (and (seq ns') (seq nd)) [ns' nd]))

                  (and (sequential? e) (= 2 (count e)))
                  (let [[ns' nd] e]
                    (when (and ns' nd) [(str ns') (str nd)]))

                  :else nil)))
        entries))

(defn- allowed-orphan-set
  "Normalize caller-declared orphaned-re-export waivers. Accepts
   [\"my.ns/foo\" ...] or [{:qn \"my.ns/foo\"} ...]. Returns #{qn-str ...}.
   Malformed entries are ignored; every UNDECLARED orphan still fails.

   The waiver exists for an op that MINTS a re-export point as its declared
   output — extract-namespace's `:alias-mode :def-private` back-compat defs.
   Such an alias is orphaned by construction the moment the op also re-points
   the callers, so reporting it asks the caller to rubber-stamp its own
   intent."
  [entries]
  (into #{}
        (keep (fn [e]
                (cond
                  (map? e)    (some-> (:qn e) str not-empty)
                  (string? e) (not-empty e)
                  (some? e)   (not-empty (str e))
                  :else       nil)))
        entries))

(declare edges-around-qns)

(defn- collect-post-edges
  "Rebuild the post-refactor :depends-on edge set restricted to qns that
   appear in `qn-universe` (the union of pre-graph endpoints). Walks the
   KG: qn -> entry-id -> outgoing + incoming edges -> neighbor qn -> pair.

   Only the edges where BOTH endpoints have resolvable qns are included,
   so orphan edges on ids stripped from the KG do not contaminate the
   diff. Returns a set of `[from-qn to-qn]`."
  [qn-universe project-id]
  (let [qn->id     (into {}
                         (keep (fn [qn]
                                 (when-let [eid (:entry-id (resolve/resolve-qn-raw qn project-id))]
                                   [qn eid])))
                         qn-universe)
        id->qn-in  (into {} (map (fn [[qn id]] [id qn])) qn->id)
        ids        (set (vals qn->id))
        out-by-id  (or (edges/batch-get-edges-from ids project-id) {})
        in-by-id   (or (edges/batch-get-edges-to   ids project-id) {})
        outgoing   (mapcat val out-by-id)
        incoming   (mapcat val in-by-id)
        resolve-ext (fn [id]
                      (or (get id->qn-in id)
                          (cut-edges/entry-id->qn id)))
        edge->pair  (fn [e]
                      (let [from-qn (resolve-ext (:kg-edge/from e))
                            to-qn   (resolve-ext (:kg-edge/to   e))]
                        (when (and from-qn to-qn)
                          [from-qn to-qn])))
        depends-on? #(= :depends-on (:kg-edge/relation %))]
    (into #{}
          (comp (filter depends-on?)
                (keep edge->pair))
          (concat outgoing incoming))))

(defn edges-around-qns
  "Snapshot the current KG's :depends-on edges touching any qn in `qns`,
   expressed as a vec of `{:from qn :to qn}` maps suitable for use as
   `:pre-graph` in `verify-isomorphism`.

   Intended use: call BEFORE a CartoPatch applies, stash the result,
   then pass to `verify-isomorphism` after the patch executes so the
   post-state can be diffed without requiring callers to hand-roll a
   pre-graph snapshot.

   Retained for back-compat. New callers should use the branch-compare
   path in `verify-isomorphism` (no pre-graph param needed — db-pre /
   db-post snapshots are taken automatically).

   Params: {:qns #{qn-string ...} :scope project-id}
   Returns: [{:from qn :to qn} ...]"
  [{:keys [qns scope]}]
  (let [project-id (carto-config/resolve-scope-or-pwd scope)
        qn-set     (into #{} qns)]
    (when (seq qn-set)
      (mapv (fn [[from to]] {:from from :to to})
            (collect-post-edges qn-set project-id)))))

(defn- broken-edges
  "For every lost edge (in pre but absent from post), check whether the
   :callee still resolves via `resolve/resolve-qn-raw`. A missing callee is a
   broken edge (call to undefined var — the hallmark of a refactor that
   moved a form without updating its callers). Returns a vec of
   `{:caller :callee :reason}` maps."
  [lost-pairs project-id]
  (into []
        (keep (fn [[caller callee]]
                (when-not (some? (resolve/resolve-qn-raw callee project-id))
                  {:caller caller
                   :callee callee
                   :reason :undefined-var})))
        lost-pairs))

(defn- source-root-candidates
  "Relative source roots to probe for a namespace file under `project-dir`,
   `src` and `test` first.

   Everything past those two comes from
   `hive-shape.fs.ops/discover-source-roots`: deps.edn `:paths` plus every
   alias `:extra-paths`, the `.hive-project.edn` `:carto :source-roots`
   walk-up chain, and the on-disk src/test/dev fallback, each filtered to
   directories that exist. Never throws; degrades to [\"src\" \"test\"]."
  [project-dir]
  (into ["src" "test"]
        (comp (filter string?) (remove #{"src" "test"}) (distinct))
        (rescue nil (file-ops/discover-source-roots project-dir))))

(defn- file-of-ns
  "Best-effort .clj/.cljc/.cljs path for a namespace within a project.
   Mirrors `resolve/snippet->location` but without an entry: resolve the
   project dir, then probe every root `source-root-candidates` reports for it
   (`src`/`test` first, then the deps-derived and declared roots) through
   `hive-shape.fs.ops/ns->file-candidates`. Returns a string path when a file
   exists on disk, nil otherwise."
  [ns-name project-id]
  (when (and ns-name (string? ns-name) (not (str/blank? ns-name)))
    (let [project-dir (or (when (and (string? project-id)
                                     (:ok (hfs/absolute-dir? project-id)))
                            project-id)
                          (when-let [qfn (resolve/try-resolve 'hive-mcp.project.tree/query-project-by-id)]
                            (:project/path (qfn project-id)))
                          (str (carto-editing-config/hive-root) "/" project-id))
          candidates  (file-ops/ns->file-candidates
                       ns-name (source-root-candidates project-dir))]
      (some (fn [candidate]
              (let [full (:ok (hfs/resolve-path project-dir candidate))]
                (when (and full (:ok (hfs/file? full))) full)))
            candidates))))

(def ^:private dynamic-resolve-ns-re
  "Matches the ns segment of a quoted symbol handed to a runtime resolver.
   OPEN over resolver spellings: any head token containing `resolve`
   (requiring-resolve, resolve, resolve/try-resolve, try-resolve-sym,
   common/resolve-fn, ...) followed by a quoted symbol, incl. the
   `(quote a.b/c)` reader form. Wrapper helpers were the FP class behind
   kanban 20260710104501 - a closed alternation missed every project-local
   resolver alias. Over-matching only ADDS permitted namespaces (fewer
   false missing-require faults), never hides a real fault class.
   Captures the namespace part."
  #"[a-zA-Z0-9._/-]*resolve[a-zA-Z0-9-]*\s+(?:'|\(quote\s+)([a-zA-Z][a-zA-Z0-9._<>!?*+=-]*)/")

(defn- dynamic-resolve-requires
  "Scan a file's raw text for namespaces reached via runtime resolution
   (`requiring-resolve` / `resolve` / `resolve/try-resolve` on a quoted symbol).
   These carry no static `:require`, yet they ARE real dependencies — the
   pervasive hive zero-coupling pattern. Returns a set of ns strings."
  [file]
  (rescue #{}
    (let [text (slurp file)]
      (into #{} (map second) (re-seq dynamic-resolve-ns-re text)))))

(defn- read-file-requires
  "Return the set of ns strings the file backing `ns-name` depends on, or
   nil when the ns declaration cannot be parsed (missing file, syntax
   error). Union of (a) static `:require` clauses parsed via
   `hive-carto.structural/ns-declaration` and (b) dynamic
   `requiring-resolve`/`resolve`/`resolve/try-resolve` targets scanned from the
   body — so lazily-resolved deps are not mis-flagged as missing requires."
  [ns-name project-id]
  (when-let [file (file-of-ns ns-name project-id)]
    (let [parsed (rescue nil
                   (structural/ns-declaration {:file file}))]
      (when (and parsed (not (:error parsed)))
        (into (into #{} (map :ns) (:requires parsed))
              (dynamic-resolve-requires file))))))

(defn- missing-requires
  "For each post-edge (u → v) where a require is genuinely needed, check that
   the caller file requires the callee namespace. Returns a vec of
   `{:ns caller-ns :needs callee-ns}` for every caller-ns that is
   missing at least one require. Deduped so each {caller-ns, callee-ns}
   pair appears at most once — a single edit typically fixes many edges.

   `auto-refer/require-needed?` decides which edges are in scope at all: a
   self-reference and a callee the dialect refers implicitly (`clojure.core`,
   `cljs.core`) need no libspec, so an edge to one can never be a fault. No ns
   form declares `clojure.core`, so without that filter every caller of a core
   fn reported a missing require no edit could clear.

   `read-file-requires` counts BOTH static `:require` clauses and dynamic
   `requiring-resolve`/`resolve`/`resolve/try-resolve` targets, so the pervasive
   hive zero-coupling pattern (lazy resolve, no static require) is not
   mis-flagged as a missing require (CARTO-ISO follow-on)."
  [post-pairs project-id]
  (let [inter-ns (keep (fn [[from to]]
                         (let [fns (cut-edges/ns-of from) tns (cut-edges/ns-of to)]
                           (when (auto-refer/require-needed? fns tns)
                             [fns tns])))
                       post-pairs)
        by-ns    (group-by first inter-ns)
        faults   (for [[caller-ns pairs] by-ns
                       :let [reqs (read-file-requires caller-ns project-id)]
                       :when reqs
                       callee-ns (->> pairs (map second) distinct)
                       :when (not (contains? reqs callee-ns))]
                   {:ns caller-ns :needs callee-ns})]
    (vec (distinct faults))))

(defn- live-call-pairs
  "Live `[caller-ns callee-ns]` call pairs for `files`, re-derived from source
   by clj-kondo rather than read from the index.

   Returns nil — never #{} — when the analysis entry point is unresolvable or
   the run fails, so a caller can tell `no calls` from `no evidence`."
  [files]
  (when (seq files)
    (when-let [analyze (resolve/try-resolve
                        'hive-carto.cartography.scan.kondo-data/resolve-for-files)]
      (rescue nil
        (let [res (analyze {:files (vec files)})]
          (when (and (map? res) (not (:error res)))
            (into #{}
                  (keep (fn [{:keys [caller-ns callee-ns]}]
                          (when (and caller-ns callee-ns)
                            [(str caller-ns) (str callee-ns)])))
                  (:call-graph res))))))))

(defn- confirm-missing-requires
  "Keep only the missing-require candidates the CURRENT source still exhibits.

   A candidate is built from mixed evidence: the CALL comes from the stored
   index, the REQUIRE is read from disk. When an earlier transaction removed
   both, the index still holds the call and the fault is manufactured — the
   require is correctly absent and only the stored edge is lying. Re-deriving
   the caller's calls from source settles which one is stale.

   Returns {:faults [candidate...] :dropped [candidate...]}. A caller whose
   file cannot be located or analysed keeps its candidates: absence of
   evidence never clears a fault."
  [candidates project-id]
  (if (empty? candidates)
    {:faults [] :dropped []}
    (let [ns->file (into {}
                         (keep (fn [{caller-ns :ns}]
                                 (when-let [f (file-of-ns caller-ns project-id)]
                                   [caller-ns f])))
                         candidates)
          live     (live-call-pairs (vals ns->file))
          stale?   (fn [{caller-ns :ns needs :needs}]
                     (boolean (and live
                                   (contains? ns->file caller-ns)
                                   (not (contains? live [caller-ns needs])))))]
      {:faults  (into [] (remove stale?) candidates)
       :dropped (into [] (filter stale?) candidates)})))

(defn- short-name
  "Last segment of a qn (`foo.bar/baz` -> `\"baz\"`). Returns nil for
   un-qualified names."
  [qn]
  (when (and qn (string? qn))
    (when-let [i (str/last-index-of qn "/")]
      (subs qn (inc i)))))

(defn- orphaned-reexports
  "A qn is an orphaned re-export when (a) it had incoming edges in the
   pre-graph, (b) has zero incoming edges in the post-graph, and (c)
   the post-graph still exhibits an outgoing edge from this qn to a form
   of the same short-name in another namespace (i.e. the re-export point
   persisted but no caller exercises it anymore). Returns a vec of qns."
  [pre-pairs post-pairs]
  (let [pre-targets  (into #{} (map second) pre-pairs)
        post-targets (into #{} (map second) post-pairs)
        lost-targets (set/difference pre-targets post-targets)
        post-out     (group-by first post-pairs)]
    (vec
     (for [qn   lost-targets
           :let [outgoing (get post-out qn)
                 sn       (short-name qn)]
           :when (and sn
                      (some (fn [[_from to]]
                              (and (= sn (short-name to))
                                   (not= (cut-edges/ns-of qn) (cut-edges/ns-of to))))
                            outgoing))]
       qn))))

(defn- fault->row
  "Strip IsoFault ADT envelope for JSON-friendly serialization. Returns
   a plain map keyed by the data fields of the variant."
  [fault]
  (case (:adt/variant fault)
    :iso/broken-edge       {:caller (:caller fault)
                            :callee (:callee fault)
                            :reason (:reason fault)}
    :iso/missing-require   {:ns    (:ns fault)
                            :needs (:needs fault)}
    :iso/orphaned-reexport {:qn (:qn fault)}
    :iso/new-edge          {:caller (:caller fault)
                            :callee (:callee fault)}
    :iso/pre-graph-unavailable {:qns    (:qns fault)
                                :reason (:reason fault)}))

(defn- classify-faults
  "Pure: given diffed pair-sets + project-id, build the `IsoFault` bags.
   Returns a map of classified ADT values grouped by variant key.

   Inputs:
     pre-pairs  — set of `[from-qn to-qn]` from snapshot
     post-pairs — set of `[from-qn to-qn]` rebuilt from KG
     project-id — resolves qns + require-files
     allowed-new-pairs — declared intentional additions
     allowed-missing-pairs — declared `[caller-ns callee-ns]` require waivers
     allowed-orphan-qns — declared re-export points the op itself minted
                          (5-arity: none)

   Output: {:broken [IsoFault...] :missing [...] :orphans [...] :new [...]
            :stale [{:ns :needs}...]} — `:stale` are missing-require candidates
   the current source no longer exhibits, dropped as stale index evidence."
  ([pre-pairs post-pairs project-id allowed-new-pairs allowed-missing-pairs]
   (classify-faults pre-pairs post-pairs project-id allowed-new-pairs
                    allowed-missing-pairs #{}))
  ([pre-pairs post-pairs project-id allowed-new-pairs allowed-missing-pairs
    allowed-orphan-qns]
   (let [lost     (set/difference pre-pairs  post-pairs)
         new-set  (set/difference (set/difference post-pairs pre-pairs)
                                  allowed-new-pairs)
         broken   (mapv #(iso-fault :iso/broken-edge %)
                        (broken-edges lost project-id))
         waived   (into []
                        (remove #(contains? allowed-missing-pairs
                                            [(:ns %) (:needs %)]))
                        (missing-requires post-pairs project-id))
         confirm  (confirm-missing-requires waived project-id)
         missing  (mapv #(iso-fault :iso/missing-require %) (:faults confirm))
         orphans  (into []
                        (comp (remove #(contains? allowed-orphan-qns %))
                              (map (fn [qn] (iso-fault :iso/orphaned-reexport {:qn qn}))))
                        (orphaned-reexports pre-pairs post-pairs))
         news     (mapv (fn [[f t]]
                          (iso-fault :iso/new-edge {:caller f :callee t}))
                        new-set)]
     {:broken  broken
      :missing missing
      :orphans orphans
      :new     news
      :stale   (:dropped confirm)})))

(def ^:private stored-evidence-hint
  "What a verdict was read FROM, and how to settle it when the INDEX is the
   stale party rather than the code."
  (str "evidence: STORED :carto index edges. Missing-require candidates are "
       "confirmed against live source before they are reported; broken-edge, "
       "orphaned-re-export and new-edge are not. If an earlier transaction "
       "changed these files, rescan with `carto scan :scope <project-id>` and "
       "re-run; to proceed as-is, declare :allowed-missing-requires "
       "[{:ns \"...\" :needs \"...\"}] or :allowed-new-edges "
       "[{:from \"...\" :to \"...\"}]."))

(defn- with-stale-evidence
  "Attach the verdict's provenance, and any missing-require candidates dropped
   because the current source no longer exhibits the call the index claims."
  [stats dropped]
  (cond-> (assoc stats
                 :evidence :stored-carto-index
                 :hint     stored-evidence-hint)
    (seq dropped) (assoc :stale-index-edges
                         (mapv #(select-keys % [:ns :needs]) dropped))))

(defn- pre-graph-unavailable
  "Branch-mode outcome for an ABSENT pre-refactor baseline: `qn-universe` is
   non-empty yet the pre-tx snapshot held zero edges, so the pre-vs-post diff
   is unprovable — every post edge would read as `:iso/new-edge` and every
   pre target as lost.

   Runs the baseline-free checks against `post-pairs` only:
   `:iso/broken-edge` (unresolvable callee) and `:iso/missing-require`
   (minus `allowed-missing-pairs` waivers and minus candidates the current
   source no longer exhibits), and gates on those two ALONE.

   Returns (r/err :iso/pre-graph-unavailable {... :broken-edges [row...]
   :missing-requires [row...]}) when either bag is non-empty, else
   (r/ok {... :isomorphic? :unverified :pre-graph :unavailable :warning str})."
  [qn-universe post-pairs project-id allowed-missing-pairs base-stats]
  (let [broken  (mapv #(iso-fault :iso/broken-edge %)
                      (broken-edges post-pairs project-id))
        waived  (into []
                      (remove #(contains? allowed-missing-pairs
                                          [(:ns %) (:needs %)]))
                      (missing-requires post-pairs project-id))
        confirm (confirm-missing-requires waived project-id)
        missing (mapv #(iso-fault :iso/missing-require %) (:faults confirm))
        notice  (iso-fault :iso/pre-graph-unavailable
                           {:qns    (vec (sort qn-universe))
                            :reason :empty-pre-snapshot})
        stats   (-> base-stats
                    (assoc :mode                  :pre-graph-unavailable
                           :pre-graph             :unavailable
                           :pre-graph-unavailable (fault->row notice)
                           :edges-checked         (count post-pairs))
                    (with-stale-evidence (:dropped confirm)))]
    (if (or (seq broken) (seq missing))
      (r/err :iso/pre-graph-unavailable
             (assoc stats
                    :isomorphic?         false
                    :broken-edges        (mapv fault->row broken)
                    :missing-requires    (mapv fault->row missing)
                    :orphaned-re-exports []
                    :new-edges           []))
      (r/ok (assoc stats
                   :isomorphic? :unverified
                   :warning     (str "pre-refactor baseline empty for "
                                     (count qn-universe)
                                     " anchor qn(s): new-edge / orphaned-re-export"
                                     " unchecked; broken-edge + missing-require"
                                     " clean against the post-refactor graph"))))))

(defn verify-isomorphism
  "Conformal-mapping verification for a post-refactor call graph.

   Params: {:anchor-qns #{qn ...}
            :pre-graph [{:from qn :to qn} ...]
            :changed-files [str ...]
            :scope project-id
            :skip-rescan? bool
            :allowed-new-edges [{:from qn :to qn} ...]
            :allowed-missing-requires [{:ns str :needs str} ...]
            :allowed-orphaned-reexports [\"ns/qn\" ...]}

   `:allowed-new-edges` declares intentional new call edges introduced by
   semantic refactors. Undeclared additions still fail as :iso/new-edge.
   `:allowed-missing-requires` waives specific {caller-ns callee-ns}
   missing-require faults (dynamic-dispatch callers the require scanner
   cannot see, an earlier bug report); every unwaived pair still
   fails as :iso/missing-require.
   `:allowed-orphaned-reexports` waives re-export points the op MINTED as its
   own declared output — extract-namespace's back-compat alias defs, which are
   orphaned by construction; every undeclared orphan still fails as
   :iso/orphaned-reexport.

   EVERY outcome carries `:rescan` — the disposition of the incremental rescan
   this run needed (`rescan-changed-files!`). A rescan that was REQUESTED and
   did not run clean makes the whole comparison vacuous (the 'post' graph would
   be the pre graph), so it is (r/err :iso/index-not-refreshed {...}) and is
   never reported as :isomorphic? true.

   Every BRANCH-MODE outcome also carries `:unindexed-anchors` — the anchors
   the index held no entry for before the rescan, i.e. the exact qns whose
   pre-refactor baseline is fabricated rather than observed.

   Branch mode (`:anchor-qns` non-empty) with an EMPTY pre-tx snapshot is a
   distinct outcome, never a clean compare: the baseline is absent, so
   new-edge / orphaned-re-export are unprovable. It gates on
   :iso/broken-edge + :iso/missing-require alone —
   (r/err :iso/pre-graph-unavailable {...}) when either is present, else
   (r/ok {:isomorphic? :unverified :pre-graph :unavailable :warning str}).

   Branch mode with a PARTIAL baseline — some anchors carried no KG entry
   before the rescan — cannot prove that an added edge leaving one of them is
   new: it may have existed in source all along and merely never been indexed.
   Those faults move out of :new-edges into :unprovable-new-edges, and when
   they are the ONLY finding the run is
   (r/err :iso/baseline-incomplete {... :unindexed-anchors [...]}) — an
   ABSTENTION that still fails every caller gate, never a confirmed
   :iso/not-isomorphic and never an :ok."
  [{:keys [anchor-qns pre-graph changed-files scope skip-rescan?
           allowed-new-edges allowed-missing-requires
           allowed-orphaned-reexports]}]
  (let [project-id      (carto-config/resolve-scope-or-pwd scope)
        changed-files   (or changed-files [])
        allowed-new     (allowed-edge-set allowed-new-edges)
        allowed-missing (allowed-missing-set allowed-missing-requires)
        allowed-orphans (allowed-orphan-set allowed-orphaned-reexports)
        branch-mode?    (boolean (seq anchor-qns))
        legacy-pairs    (when-not branch-mode? (edge-seq->set pre-graph))]
    (cond
      (and (not branch-mode?) (empty? legacy-pairs))
      (do (when-not skip-rescan?
            (wpool/submit! @resolve/bg-pool
                           (fn []
                             (r/rescue-log
                              "verify-isomorphism/rescan-no-op" nil
                              (rescan-changed-files! changed-files project-id)))))
          (r/ok {:forms-verified 0
                 :edges-checked  0
                 :mode           :no-op
                 :isomorphic?    true
                 :rescan         {:status :async}}))

      branch-mode?
      (let [qn-universe (into #{} anchor-qns)]
        (resolve/run-budgeted
         :carto-verify-isomorphism
         (fn []
           (let [pre-pairs  (collect-post-edges qn-universe project-id)
                 ;; BEFORE the rescan: which anchors the index had never seen.
                 ;; After it every changed file is indexed and the distinction
                 ;; is unrecoverable.
                 unindexed  (unindexed-anchors qn-universe project-id)
                 rescan     (rescan-report! changed-files project-id skip-rescan?)
                 post-pairs (collect-post-edges qn-universe project-id)
                 base-stats {:forms-verified (count qn-universe)
                             :edges-checked  (count pre-pairs)
                             :mode           :branch-compare
                             :rescan         rescan
                             :unindexed-anchors (vec (sort unindexed))
                             :allowed-new-edges (count allowed-new)
                             :allowed-missing-requires (count allowed-missing)
                             :allowed-orphaned-reexports (count allowed-orphans)}]
             (cond
               (not (index-refreshed? rescan))
               (r/err :iso/index-not-refreshed
                      (assoc base-stats
                             :isomorphic?          :unverified
                             :verify-inconclusive? true
                             :warning (rescan-warning rescan (count changed-files))))

               (and (seq qn-universe) (empty? pre-pairs))
               (pre-graph-unavailable qn-universe post-pairs project-id
                                      allowed-missing base-stats)

               :else
               (let [{:keys [broken missing orphans new stale]}
                     (classify-faults pre-pairs post-pairs project-id allowed-new
                                      allowed-missing allowed-orphans)
                     {:keys [provable unprovable]} (split-new-edges new unindexed)
                     confirmed? (boolean (or (seq broken) (seq missing)
                                             (seq orphans) (seq provable)))
                     stats      (-> base-stats
                                    (assoc :unprovable-new-edges
                                           (mapv fault->row unprovable))
                                    (with-stale-evidence stale))]
                 (cond
                   (and (not confirmed?) (empty? unprovable))
                   (r/ok (with-stale-evidence (assoc base-stats :isomorphic? true)
                                              stale))

                   confirmed?
                   (r/err :iso/not-isomorphic
                          (assoc stats
                                 :isomorphic?         false
                                 :broken-edges        (mapv fault->row broken)
                                 :missing-requires    (mapv fault->row missing)
                                 :orphaned-re-exports (mapv fault->row orphans)
                                 :new-edges           (mapv fault->row provable)))

                   :else
                   (r/err :iso/baseline-incomplete
                          (assoc stats
                                 :isomorphic?          :unverified
                                 :verify-inconclusive? true
                                 :baseline             :incomplete
                                 :broken-edges         []
                                 :missing-requires     []
                                 :orphaned-re-exports  []
                                 :new-edges            []
                                 :warning
                                 (str "the index held no pre-refactor baseline for "
                                      (count unindexed) " anchor qn(s), so the "
                                      (count unprovable) " added edge(s) leaving them"
                                      " cannot be proven new — they may have existed"
                                      " in source all along. Rescan the scope and"
                                      " re-run, or declare them via"
                                      " :allowed-new-edges."))))))))
         (r/err :iso/budget-exhausted
                {:isomorphic?          :unknown
                 :verify-inconclusive? true
                 :forms-verified       (count qn-universe)
                 :edges-checked        0
                 :mode                 :branch-compare})))

      :else
      (let [qn-universe (into #{} (mapcat identity) legacy-pairs)]
        (resolve/run-budgeted
         :carto-verify-isomorphism
         (fn []
           (let [rescan     (rescan-report! changed-files project-id skip-rescan?)
                 post-pairs (collect-post-edges qn-universe project-id)
                 base-stats {:forms-verified (count qn-universe)
                             :edges-checked  (count legacy-pairs)
                             :mode           :pre-graph
                             :rescan         rescan
                             :allowed-new-edges (count allowed-new)
                             :allowed-missing-requires (count allowed-missing)
                             :allowed-orphaned-reexports (count allowed-orphans)}]
             (if-not (index-refreshed? rescan)
               (r/err :iso/index-not-refreshed
                      (assoc base-stats
                             :isomorphic?          :unverified
                             :verify-inconclusive? true
                             :warning (rescan-warning rescan (count changed-files))))
               (let [{:keys [broken missing orphans new stale]}
                     (classify-faults legacy-pairs post-pairs project-id allowed-new
                                      allowed-missing allowed-orphans)
                     iso?  (and (empty? broken) (empty? missing)
                                (empty? orphans) (empty? new))
                     stats (with-stale-evidence base-stats stale)]
                 (if iso?
                   (r/ok (assoc stats :isomorphic? true))
                   (r/err :iso/not-isomorphic
                          (assoc stats
                                 :isomorphic?         false
                                 :broken-edges        (mapv fault->row broken)
                                 :missing-requires    (mapv fault->row missing)
                                 :orphaned-re-exports (mapv fault->row orphans)
                                 :new-edges           (mapv fault->row new))))))))
         (r/err :iso/budget-exhausted
                {:isomorphic?          :unknown
                 :verify-inconclusive? true
                 :forms-verified       (count qn-universe)
                 :edges-checked        (count legacy-pairs)
                 :mode                 :pre-graph}))))))