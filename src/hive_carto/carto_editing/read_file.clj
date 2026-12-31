;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.read-file
  "File-level (and region-level) enriched read — make carto the DEFAULT way
   to read code.

   Where `read-form` (interceptors.chain) enriches ONE qn and `build-enrichment`
   (carto-editing.enrichment) decorates a file's snippets only as a `:file/read`
   interceptor SIDE-EFFECT, `read-file` is a FIRST-CLASS, budgeted, queryable op:
   it composes the existing per-form enrichment over every top-level form of a
   file and synthesizes 'how this file relates to the rest of the codebase'.

   What it produces (per `mode`):
     - per-form summary: qn, line, form-type, visibility, docstring, staleness
     - inbound callers + outbound callees (classified in-file/in-project/external,
       cross-project names resolved in :full mode)
     - protocols implemented
     - file-level relations: distinct inbound/outbound neighbours grouped by ns,
       fan-in / fan-out, impact-radius (depth-1: who breaks if this file changes)
     - KG-neighbour memories (decisions/conventions/notes linked via
       applies-to / derived-from / refines / supersedes / depends-on edges) — :full
     - synthesis: a one-paragraph + structured 'relates-to-codebase' summary

   CPPB layering:
     - Collect (effectful, boundary): `collect-inputs` — ns→forms via the carto
       tag scan, ONE batched `batch-get-edges-to/from` over every form id, and a
       bulk id→qn map for neighbour naming. `resolve-memories` resolves capped
       candidate memory ids.
     - Promote (pure): `dedup-forms-by-qn`, `entry->form-meta`, `classify-neighbor`,
       `enrich-form`.
     - Pipeline (pure): `collect-file-relations`, `synthesize`, `build-read-file`.
     - Boundary (effectful): `read-file` — gate + hard wall-clock budget mirroring
       `queries/run-budgeted` so a wide fan-out can never hang the event loop.

   Reuses, never reinvents: enrichment/edge->neighbor, bridges batch-edge +
   query-memory facades, carto-editing.config budgets, carto-editing.errors
   Result envelope (so `carto-editing-status` surfaces this op too)."
  (:require [clojure.string :as str]
            [rewrite-clj.zip :as z]
            [hive-dsl.result :as r :refer [rescue]]
            [hive-weave.gate :as gate]
            [hive-weave.parallel :as wp]
            [hive-weave.safe :as ws]
            [hive-shape.parse.meta :as pmeta]
            [hive-carto.carto-editing.bridges :as bridges]
            [hive-carto.carto-editing.config :as cfg]
            [hive-carto.carto-editing.enrichment :as enrich]
            [hive-carto.carto-editing.errors :as cerr]
            [hive-carto.artisan.carto.read.edge-helpers :as ehelp]
            [hive-carto.structural :as structural]
            [clojure.java.io :as io]
            [hive-carto.cartography.identity :as cid]
            [hive-carto.cartography.config :as carto-cfg]
            [hive-carto.cartography.scan.tags :as scan-tags]
            [hive-carto.artisan.carto.read.scope-catalog :as catalog]))

;; =============================================================================
;; Tunables — bounded fan-out per enrichment mode
;; =============================================================================

(def ^:private modes #{:auto :full :minimal :raw})

(defn coerce-mode
  "Normalise `mode` to a keyword in #{:auto :full :minimal :raw}. Accepts kw or
   string; defaults to :auto."
  [mode]
  (let [k (cond (keyword? mode) mode
                (string? mode)  (keyword mode)
                :else           :auto)]
    (if (modes k) k :auto)))

(defn neighbor-cap
  "Max neighbour rows surfaced per form per direction. Counts are always exact;
   the cap only bounds the materialised list so a 5000-caller hub does not blow
   the response. :minimal keeps it tight, :full lets a reviewer see more."
  [mode]
  (case mode :minimal 5 :full 40 15))

(defn memory-cap
  "Max KG-neighbour memory candidates resolved. Only :full pays for this."
  [mode]
  (case mode :full 25 0))

(def ^:private max-forms
  "Hard ceiling on forms enriched per file. Bounds the batch-edge fan-out so a
   pathological mega-namespace cannot exceed the tool budget. Files past this
   are truncated (flagged :truncated? true)."
  600)

;; Relations that link a code form to a *memory* (decision/convention/note/…)
;; rather than to another code form. Used to harvest KG-neighbour memories.
(def ^:private memory-relations
  #{:applies-to :derived-from :refines :supersedes :contradicts :depends-on :implements})

;; =============================================================================
;; Tag helpers (pure)
;; =============================================================================

(defn extract-tag
  "Extract the value of a prefixed tag, e.g. (extract-tag \"qn:\" tags).

   Re-export of `scan.tags/extract-tag`."
  [prefix tags]
  (scan-tags/extract-tag prefix tags))

(defn form-line
  "Parse the `line:<n>` tag of a snippet entry to a long, or nil."
  [entry]
  (some-> (extract-tag "line:" (:tags entry)) (parse-long)))

(defn ns-of
  "Namespace portion of a qn (`foo.bar/baz` -> `foo.bar`), or nil."
  [qn]
  (when (and (string? qn) (str/includes? qn "/"))
    (subs qn 0 (str/last-index-of qn "/"))))

(defn qn->short-name
  "Short name of a qn (`foo.bar/baz` -> `baz`), or the qn unchanged when
   unqualified."
  [qn]
  (when (string? qn)
    (let [i (str/last-index-of qn "/")]
      (if i (subs qn (inc i)) qn))))

;; =============================================================================
;; Docstring (pure) — AST-based, mirrors queries/extract-docstring (no file IO)
;; =============================================================================

(defn form-docstring
  "Pull a docstring out of a top-level def-form snippet via rewrite-clj.
   Returns nil for non-def forms, unparseable content, or no docstring slot."
  [content]
  (when (and (string? content) (seq content))
    (rescue nil
      (let [zloc (z/of-string content)]
        (when (and zloc (= :list (z/tag zloc)))
          (let [op (z/down zloc)]
            (when (and op
                       (symbol? (z/sexpr op))
                       (str/starts-with? (name (z/sexpr op)) "def"))
              (pmeta/extract-docstring op))))))))

;; =============================================================================
;; Promote (pure) — forms + neighbour classification
;; =============================================================================

(defn canonical-entry?
  "True when `entry`'s stored id IS the canonical id for (`qn`, its project).

   Identity is UUID v5 over (qn, project-id), so the SAME form indexed under a
   non-canonical scope spelling mints a different id and its row survives beside
   the canonical one. Delegates the canonicalize-then-hash step to
   `cid/canonical-id-for`, which is the single definition of that rule."
  [entry qn]
  (boolean
   (when-let [want (cid/canonical-id-for qn (:project-id entry))]
     (= (str (:id entry)) (str want)))))

(defn dedup-forms-by-qn
  "Snippet entries -> distinct-by-qn vec, sorted by source line. Entries lacking
   a qn are dropped.

   Collision policy: a CANONICALLY identified row always wins its qn. Among rows
   that are all canonical or all not, the last to arrive wins, as before - so a
   qn with no canonical row keeps its previous answer rather than disappearing.

   Arrival order here is the vectordb's scroll order concatenated across the
   scope bucket, which is why last-wins alone let this and `carto search`
   disagree about the same form's line."
  [entries]
  (->> entries
       (reduce (fn [acc e]
                 (if-let [qn (extract-tag "qn:" (:tags e))]
                   (let [cur (get acc qn)]
                     (if (and cur
                              (canonical-entry? cur qn)
                              (not (canonical-entry? e qn)))
                       acc
                       (assoc acc qn e)))
                   acc))
               {})
       vals
       (sort-by (fn [e] [(or (form-line e) Long/MAX_VALUE)
                         (or (extract-tag "qn:" (:tags e)) "")]))
       vec))

(defn forms-in-region
  "Keep only entries whose source line falls within [start end] (inclusive)."
  [entries [start end]]
  (filterv (fn [e]
             (when-let [l (form-line e)]
               (and (<= start l) (<= l end))))
           entries))

(defn entry->form-meta
  "Project a snippet entry to the stable per-form metadata map."
  [entry]
  (let [tags (:tags entry)]
    {:qn         (extract-tag "qn:" tags)
     :form-type  (extract-tag "form:" tags)
     :visibility (or (extract-tag "vis:" tags) "public")
     :line       (form-line entry)
     :lang       (extract-tag "lang:" tags)
     :entry-id   (:id entry)
     :content    (:content entry)}))

(defn classify-neighbor
  "Classify a neighbour node-id relative to the file under read.

   ctx: {:file-qns set<qn> :id->info {id -> {:qn :scope}} :this-scope str}
   -> {:id :qn :rel-scope :in-file|:in-project|:external}.

   :in-file when the neighbour's qn is also a form of this file; :in-project
   when it resolves to a qn in the same project scope; :external otherwise
   (including unresolved ids — cross-project code or memory nodes)."
  [neighbor-id {:keys [file-qns id->info this-scope]}]
  (let [{:keys [qn scope]} (get id->info neighbor-id)]
    {:id        neighbor-id
     :qn        qn
     :rel-scope (cond
                  (and qn (contains? file-qns qn)) :in-file
                  (nil? qn)                        :external
                  (= scope this-scope)             :in-project
                  :else                            :external)}))

(defn- edges-of-relation
  [edges rel neighbor-key self-id]
  (->> edges
       (filter #(= rel (:kg-edge/relation %)))
       (keep neighbor-key)
       (remove #(= % self-id))
       distinct
       vec))

(defn enrich-form
  "Enrich one form-meta with its KG edges.

   edge-maps: {:incoming {id->[edge]} :outgoing {id->[edge]}} (pre-fetched).
   ctx: classification context (see classify-neighbor).
   Returns the per-form summary map. caller/callee COUNTS are exact; the
   materialised :callers/:callees lists are capped by `neighbor-cap`. Self-loops
   to the form's own qn (legacy duplicate snippets) are dropped. :docstring is
   taken from the resolved `(:docstring form-meta)` (backfilled at the boundary)."
  [{:keys [entry-id qn] :as form-meta} {:keys [incoming outgoing]} ctx mode]
  (let [in-edges   (get incoming entry-id [])
        out-edges  (get outgoing entry-id [])
        cap        (neighbor-cap mode)
        caller-ids (edges-of-relation in-edges  :depends-on :kg-edge/from entry-id)
        callee-ids (edges-of-relation out-edges :depends-on :kg-edge/to   entry-id)
        impl-ids   (edges-of-relation out-edges :implements :kg-edge/to   entry-id)
        ->n        (fn [id] (classify-neighbor id ctx))
        ;; Drop self-loops by qn (duplicate snippet ids of the same qn).
        not-self   (fn [rows] (remove #(= qn (:qn %)) rows))
        callers    (vec (not-self (map ->n caller-ids)))
        callees    (vec (not-self (map ->n callee-ids)))
        implements (vec (map ->n impl-ids))
        staleness  (enrich/compute-staleness-score
                    {:staleness-alpha (:staleness-alpha form-meta)
                     :staleness-beta  (:staleness-beta form-meta)})]
    (cond-> {:qn           qn
             :line         (:line form-meta)
             :form-type    (:form-type form-meta)
             :visibility   (:visibility form-meta)
             :caller-count (count callers)
             :callee-count (count callees)
             :callers      (vec (take cap callers))
             :callees      (vec (take cap callees))
             :implements   implements
             :staleness    staleness}
      (not= mode :minimal) (assoc :docstring (:docstring form-meta)))))

;; =============================================================================
;; Pipeline (pure) — file-level relations + synthesis
;; =============================================================================

(defn- outside-file?
  "A neighbour row representing a relation that crosses THIS file's boundary."
  [row]
  (contains? #{:in-project :external} (:rel-scope row)))

(defn- group-by-ns
  "Distinct neighbour rows -> [{:ns ns :count n :qns [qn…]} …] sorted by count."
  [rows]
  (->> rows
       (map (fn [r] (or (:qn r) (:id r))))
       distinct
       (group-by ns-of)
       (map (fn [[ns qns]] {:ns ns :count (count qns) :qns (vec (sort qns))}))
       (sort-by (comp - :count))
       vec))

(defn collect-file-relations
  "Aggregate per-form neighbours into file-level relations.

   Returns:
     {:inbound-callers  [{:ns :count :qns}]   ; who depends on this file
      :outbound-callees [{:ns :count :qns}]   ; what this file depends on
      :implements       [qn…]                 ; protocols implemented
      :fan-in           int   :fan-out int
      :impacted-callers [qn…] :impact-radius int}  ; depth-1 'what breaks'"
  [enriched-forms]
  (let [ext-callers (->> enriched-forms (mapcat :callers) (filter outside-file?))
        ext-callees (->> enriched-forms (mapcat :callees) (filter outside-file?))
        impls       (->> enriched-forms (mapcat :implements)
                         (keep #(or (:qn %) (:id %))) distinct sort vec)
        caller-qns  (->> ext-callers (keep #(or (:qn %) (:id %))) distinct sort vec)
        callee-qns  (->> ext-callees (keep #(or (:qn %) (:id %))) distinct sort vec)]
    {:inbound-callers  (group-by-ns ext-callers)
     :outbound-callees (group-by-ns ext-callees)
     :implements       impls
     :fan-in           (count caller-qns)
     :fan-out          (count callee-qns)
     :impacted-callers caller-qns
     :impact-radius    (count caller-qns)}))

(defn classify-coupling
  "Coupling shape from fan-in/fan-out: :isolated | :sink | :source | :balanced.
   :sink = many depend on it (stable core); :source = it depends on many
   (orchestrator/leaf consumer)."
  [fan-in fan-out]
  (cond
    (and (zero? fan-in) (zero? fan-out)) :isolated
    (> fan-in (* 2 (max 1 fan-out)))     :sink
    (> fan-out (* 2 (max 1 fan-in)))     :source
    :else                                :balanced))

(defn synthesize
  "Build the 'how this file relates to the codebase' synthesis from enriched
   forms + file relations. Pure.

   Two independent signals, never conflated:
     :decay?  access-decay — some form's Beta staleness score exceeds 0.5.
              An index-hygiene hint about form entries, NOT about the file.
     :stale?  disk-vs-index divergence, three-valued like
              `cartography.staleness/marker`: true when `file-missing?` (the
              index holds forms for a file absent from disk), ABSENT when
              unknown. Never false while `file-missing?` is true."
  [{:keys [ns enriched relations file-missing?]}]
  (let [n        (count enriched)
        public   (count (filter #(= "public" (:visibility %)) enriched))
        private  (- n public)
        type-hist (into (sorted-map) (frequencies (keep :form-type enriched)))
        fan-in   (:fan-in relations)
        fan-out  (:fan-out relations)
        coupling (classify-coupling fan-in fan-out)
        in-nss   (count (:inbound-callers relations))
        out-nss  (count (:outbound-callees relations))
        hubs     (->> enriched
                      (filter #(pos? (long (or (:caller-count %) 0))))
                      (sort-by (comp - long #(or (:caller-count %) 0)))
                      (take 3)
                      (mapv (fn [f] {:qn (:qn f) :caller-count (:caller-count f)}))
                      vec)
        decay?   (boolean (some #(> (double (or (:staleness %) 0.0)) 0.5) enriched))
        coupling-phrase (case coupling
                          :isolated "Isolated — no external call edges (entry point, dead code, or unscanned callers)."
                          :sink     "Sink — many forms depend ON this file; treat as a stable core, changes ripple widely."
                          :source   "Source — this file depends on many others; an orchestrator/consumer, sensitive to upstream change."
                          :balanced "Balanced fan-in/out — a mid-pipeline module.")
        summary  (str (or ns "?") ": " n " form(s) (" public " public, " private " private). "
                      "Depended on by " fan-in " external form(s) across " in-nss " namespace(s); "
                      "depends on " fan-out " external form(s) across " out-nss " namespace(s). "
                      coupling-phrase
                      (when (seq hubs)
                        (str " Hub form(s): " (str/join ", " (map :qn hubs)) "."))
                      (when decay? " ⚠ contains decayed form(s) — re-scan recommended.")
                      (when file-missing?
                        (str " ⚠ ABSENT FROM DISK: this file no longer exists; the "
                             n " form(s) above are a stale index tombstone, not live"
                             " code. Re-scan (or delete-file) to reap them.")))]
    (cond-> {:summary        summary
             :coupling       coupling
             :type-histogram type-hist
             :public         public
             :private        private
             :hub-forms      hubs
             :decay?         decay?}
      file-missing? (assoc :stale? true))))

;; =============================================================================
;; KG-neighbour memories (pure candidate selection + pure projection)
;; =============================================================================

(defn candidate-memory-ids
  "Distinct neighbour node-ids reachable from this file's forms via
   `memory-relations` that do NOT resolve to a code form (not in id->info,
   not one of this file's own ids) — i.e. likely memory entries. Capped.
   Pure given the pre-fetched edge maps."
  [{:keys [file-ids incoming outgoing id->info]} cap]
  (when (pos? (long cap))
    (let [neighbor (fn [edge self-id] (enrich/edge->neighbor edge self-id))
          mem-rel? (fn [e] (contains? memory-relations (:kg-edge/relation e)))
          ids      (into #{}
                         (comp
                          (mapcat (fn [id]
                                    (concat (map #(when (mem-rel? %) (neighbor % id))
                                                 (get incoming id []))
                                            (map #(when (mem-rel? %) (neighbor % id))
                                                 (get outgoing id [])))))
                          (remove nil?)
                          (remove file-ids)
                          (remove #(contains? id->info %)))
                         file-ids)]
      (vec (take cap ids)))))

(defn path-suffix-match?
  "Pure. True when `rel`, a path stored on a memory :applies-to edge, names
   the file at absolute path `abs`: either the same absolute path, or a
   relative path of at least two segments that is a whole-segment tail of
   `abs` (\"src/a/b.clj\" names \"/w/proj/src/a/b.clj\", never
   \"/w/proj/src/xa/b.clj\"; a bare \"b.clj\" names nothing).
   Memory edges store project-relative paths while carto stores absolute
   ones, so the join is made here, at the read boundary, and neither store
   is rewritten."
  [abs rel]
  (boolean
   (and (string? abs) (string? rel) (not (str/blank? rel))
        (or (= abs rel)
            (and (not (str/starts-with? rel "/"))
                 (str/includes? rel "/")
                 (str/ends-with? abs (str "/" rel)))))))

(defn path-tails
  "Pure. Every relative tail of absolute path `abs` that holds at least two
   segments, longest first: \"/w/p/src/a.clj\" -> [\"w/p/src/a.clj\"
   \"p/src/a.clj\" \"src/a.clj\"]. A bare file name is never a tail, since
   it would join every same-named file in the workspace. These are the exact
   strings a memory :applies-to edge can hold for the file, so a lookup by
   them is an indexed equality join rather than a scan."
  [abs]
  (if-not (string? abs)
    []
    (let [segs (vec (remove str/blank? (str/split abs #"/")))]
      (mapv #(str/join "/" (subvec segs %))
            (range 0 (max 0 (dec (count segs))))))))

(defn file-memory-ids
  "Pure. Distinct memory ids (`:from`) of the [from to] :applies-to rows
   whose `to` names the file at `abs` (see `path-suffix-match?`), in row
   order."
  [abs rows]
  (into []
        (comp (filter (fn [[_ to]] (path-suffix-match? abs to)))
              (map first)
              (distinct))
        rows))

(defn merge-memory-candidates
  "Pure. Form-edge candidates first (they name a form of this file), then
   file-path candidates, distinct, capped at `cap`."
  [edge-ids file-ids cap]
  (if (pos? (long cap))
    (vec (take cap (distinct (concat edge-ids file-ids))))
    []))

(defn project-memory
  "Project a resolved memory entry to a compact neighbour-memory row, or nil
   when the entry is actually a code form (carries the \"carto\" tag) or is
   unresolved."
  [entry]
  (when (and (map? entry)
             (not (some #(= "carto" %) (:tags entry))))
    (let [content (:content entry)
          preview (when (string? content)
                    (let [c (str/trim content)]
                      (if (> (count c) 200) (str (subs c 0 200) "…") c)))]
      {:id      (:id entry)
       :type    (some-> (:type entry) name)
       :tags    (vec (remove #(str/starts-with? (str %) "scope:") (:tags entry)))
       :preview preview})))

;; =============================================================================
;; build-read-file (pure pipeline assembler)
;; =============================================================================

(defn build-read-file
  "Pure assembler: given all pre-fetched inputs, produce the full read-file
   payload. Effect-free — every collector result is passed in. This is the
   trifecta-tested core.

   inputs:
     :file str   :ns str   :scope str   :mode kw
     :forms      [snippet-entry…]           ; raw, pre-dedup
     :incoming   {id->[edge]} :outgoing {id->[edge]}
     :id->info   {id -> {:qn :scope}}       ; neighbour naming (bulk scan)
     :docstrings {short-name -> docstring}  ; backfilled (qdrant excludes :content)
     :region     [start end] | nil          ; region-level read
     :memories   [resolved-entry…] | nil     ; :full mode KG-neighbour memories
     :file-missing? bool                    ; `file` is absent from disk

   When :file-missing?, the payload is stamped :file-missing? true and
   :index-ghost? (true iff index rows were nevertheless served), and the
   synthesis carries :stale? true — index rows for a deleted file are a
   tombstone, never live content."
  [{:keys [file ns scope mode forms incoming outgoing id->info docstrings region
           memories file-missing?]}]
  (let [mode      (coerce-mode mode)
        docstrings (or docstrings {})
        deduped   (dedup-forms-by-qn forms)
        scoped    (if region (forms-in-region deduped region) deduped)
        truncated? (> (count scoped) max-forms)
        scoped    (vec (take max-forms scoped))
        file-qns  (set (keep #(extract-tag "qn:" (:tags %)) scoped))
        file-ids  (set (map :id scoped))
        ctx       {:file-qns file-qns :file-ids file-ids
                   :id->info (or id->info {}) :this-scope scope}
        resolve-doc (fn [m]
                      (when (not= mode :minimal)
                        (or (get docstrings (qn->short-name (:qn m)))
                            (form-docstring (:content m)))))
        metas     (mapv (fn [e]
                          (let [m (entry->form-meta e)]
                            (assoc m :docstring (resolve-doc m))))
                        scoped)
        edge-maps {:incoming (or incoming {}) :outgoing (or outgoing {})}
        enriched  (mapv #(enrich-form % edge-maps ctx mode) metas)
        relations (collect-file-relations enriched)
        synthesis (synthesize {:ns ns :enriched enriched :relations relations
                               :file-missing? file-missing?})
        mem-rows  (when (= mode :full)
                    (vec (keep project-memory (or memories []))))]
    (cond-> {:command    "read-file"
             :file       file
             :ns         ns
             :scope      scope
             :mode       mode
             :form-count (count enriched)
             :forms      enriched
             :relations  relations
             :synthesis  synthesis}
      region            (assoc :region (vec region))
      (seq mem-rows)    (assoc :neighbor-memories mem-rows)
      truncated?        (assoc :truncated? true :truncated-at max-forms)
      file-missing?     (assoc :file-missing? true
                               :index-ghost?  (boolean (seq enriched))))))

;; =============================================================================
;; Collect (effectful boundary) — gather inputs via the carto facades
;; =============================================================================

(defn- build-id->info
  "Reduce a bulk carto scan into {id -> {:qn :scope}}."
  [entries default-scope]
  (into {}
        (keep (fn [e]
                (when-let [qn (extract-tag "qn:" (:tags e))]
                  [(:id e) {:qn qn :scope (or (:project-id e) default-scope)}])))
        entries))

(defn neighbor-ids
  "Every node id the pre-fetched edge maps name as a neighbour of one of
   `ids`, excluding `ids` themselves. Pure."
  [ids incoming outgoing]
  (let [own (set ids)]
    (into #{}
          (comp (mapcat (fn [id]
                          (map #(enrich/edge->neighbor % id)
                               (concat (get incoming id []) (get outgoing id [])))))
                (remove nil?)
                (remove own))
          ids)))

(def ^:private neighbor-batch-size
  "Ids per by-id read when naming neighbours."
  1000)

(defn collect-neighbor-info
  "Effectful: {id -> {:qn :scope}} for the neighbour ids a file's edges name.

   Reads exactly those ids, in by-id batches, instead of scrolling the scope
   (and in :full mode the whole collection) to find the few it needs. That
   scroll was 20K rows WITH content per read-file, and in :full mode it
   silently missed every neighbour past the first 20K rows of a larger
   collection.

   Outside :full mode only neighbours stored under a spelling of `scope`
   (`bridges/scope-bucket`) are named, which is what the scoped scroll
   returned. When the facade cannot batch reads, falls back to the scope's
   cached naming map (`scope-catalog/scope-info`: tags and project-id of
   every row, read page by page once per scope write); :full mode then names
   only in-scope neighbours rather than scroll every scope."
  [neighbor-ids scope mode]
  (let [batch-get (bridges/try-resolve 'hive-carto.cartography.vectordb-facade/get-entries-by-ids)]
    (cond
      (empty? neighbor-ids)
      {}

      batch-get
      (let [bucket  (set (bridges/scope-bucket scope))
            entries (into []
                          (mapcat #(or (rescue nil (batch-get (vec %))) []))
                          (partition-all neighbor-batch-size (sort neighbor-ids)))]
        (build-id->info (if (= mode :full)
                          entries
                          (filter #(contains? bucket (:project-id %)) entries))
                        scope))

      :else
      (select-keys (or (rescue nil (catalog/scope-info (bridges/scope-bucket scope))) {})
                   neighbor-ids))))

(defn collect-docstrings
  "ONE bounded structural parse of `file` -> {short-name -> docstring}.

   The qdrant carto backend's query-entries projection excludes :content, so
   docstrings cannot be recovered from the snippet index. A single
   `hive-carto.structural/outline` of the file (not N per-form reads) backfills
   them. Returns {} on any failure (file missing, parser unavailable, or an
   outline that answers {:error ...})."
  [file]
  (rescue {}
    (let [o (structural/outline {:file file})]
      (if (or (nil? o) (:error o))
        {}
        (into {}
              (keep (fn [f]
                      (when (and (:name f) (:docstring f))
                        [(:name f) (:docstring f)])))
              (:forms o))))))

(defn label-ns
  "The :ns a read of `file` answers. Pure.

   `path-ns` is the path derivation, `forms0` what it found in the index,
   `forms` what the read serves (the file: tag recovery when `forms0` is
   empty). A Clojure file names its ns after its path, so `path-ns` stands
   whenever there is one. A .cljel file need not: ClojureElisp takes the
   declared (ns ...) as the prefix of every emitted elisp name, so
   src/cljel/flow.cljel declaring (ns flow) is indexed under flow and its
   forms are flow/<name>, while its path reads cljel.flow. When the path derivation found none of the
   file's forms, the label is the ns the scan stored them under."
  [file path-ns forms0 forms]
  (let [stored (some->> forms first :tags (bridges/extract-tag "ns:"))]
    (cond
      (nil? path-ns) stored
      (and (empty? forms0) (some? stored)
           (str/ends-with? (str file) ".cljel")) stored
      :else path-ns)))

(defn collect-inputs
  "Effectful: gather forms + edge maps + id->qn naming map + docstrings for `file`.

   :forms      via [carto ns:<ns>] tag scan (no file IO — same path as the
               freshness interceptor / query-namespace).
   :incoming :outgoing via ONE batch-get-edges-to/from over every form id,
               read from the :carto slot scope-filtered (parity with
               carto_callers/carto_callees).
   :id->info   bulk [carto] scan in `scope` for in-project neighbour naming;
               in :full mode a second cross-project (nil-scope) scan extends it.
   :docstrings ONE structural outline of the file (non-minimal modes) — the
               carto index drops :content, so docstrings are backfilled here."
  [file scope mode]
  (let [ns0      (bridges/file-path->ns-name file)
        forms0   (if ns0 (vec (bridges/query-memory ["carto" (str "ns:" ns0)] scope :limit 2000)) [])
        ;; Extra-path / :carto :source-roots recovery: file-path->ns-name only
        ;; strips src/test/dev/resources roots, so a file under e.g. schemas/
        ;; yields ns0=nil and forms0=[] even though its forms ARE snippet-indexed
        ;; (tagged file:<abs> + ns:<ns>). Recover them by the on-disk file: tag
        ;; and adopt the ns the indexer actually stored.
        by-file  (when (empty? forms0)
                   (vec (bridges/query-memory ["carto" (str "file:" file)] scope :limit 2000)))
        forms    (if (seq forms0) forms0 (or by-file []))
        ns       (label-ns file ns0 forms0 forms)
        ids      (mapv :id forms)
        incoming (when (seq ids) (ehelp/batch-get-edges-to ids scope))
        outgoing (when (seq ids) (ehelp/batch-get-edges-from ids scope))
        id->info (collect-neighbor-info
                  (neighbor-ids ids (or incoming {}) (or outgoing {}))
                  scope mode)
        docstrings (when (not= mode :minimal) (collect-docstrings file))]
    {:ns ns :forms forms :incoming (or incoming {}) :outgoing (or outgoing {})
     :id->info id->info :docstrings (or docstrings {})}))

(defn resolve-memories
  "Effectful: resolve capped candidate memory ids to entries via the carto
   facade. Bounded concurrency + per-item timeout via bounded-pmap. Unresolved
   ids (get-entry miss) contribute nothing — honest degradation."
  [candidate-ids]
  (if (empty? candidate-ids)
    []
    (let [opts (cfg/pmap-opts)]
      (->> (wp/bounded-pmap (assoc opts :fallback nil)
                            (fn [id] (bridges/get-entry id))
                            (vec candidate-ids))
           (filter map?)
           vec))))

(defn collect-file-memory-ids
  "Effectful: ids of memories whose :applies-to edge names `file` by path
   (absolute, or any relative tail of it). The lookup is by exact strings
   (`path-tails`), and `file-memory-ids` re-checks each row against the
   whole-segment rule. [] when `file` is blank or the store is absent."
  [file]
  (if (str/blank? file)
    []
    (file-memory-ids file
                     (sort (bridges/applies-to-rows
                            (cons file (path-tails file)))))))

;; =============================================================================
;; Budget + gate — mirror queries/run-budgeted so a wide fan-out cannot hang
;; =============================================================================

(def ^:private read-file-gate
  (gate/gate {:permits    8
              :timeout-ms 30000
              :name       "carto/read-file"}))

(defn- run-budgeted
  "Run `thunk` under the read-file gate with a hard wall-clock budget. On
   timeout cancels the future + returns `timeout-val` carrying a budget-exhausted
   Result, and records it for carto-editing-status."
  [stage thunk timeout-val]
  (let [budget-ms (cfg/tool-budget-ms)
        fut       (future
                    (try
                      (gate/with-gate read-file-gate (thunk))
                      (catch Exception e
                        (cerr/record-result!
                         stage (cerr/carto-err :carto/query-failed
                                               {:stage stage :message (ex-message e)}))
                        timeout-val)))
        result    (ws/deref-safe fut budget-ms ::warming)]
    (if (= result ::warming)
      (do (future-cancel fut)
          (let [err (cerr/carto-err :carto/budget-exhausted
                                    {:stage stage :budget-ms budget-ms})]
            (cerr/record-result! stage err)
            (cerr/attach-result timeout-val err)))
      (do (when-let [r (cerr/result-of result)]
            (cerr/record-result! stage r))
          result))))

;; =============================================================================
;; Public entry — read-file (file-level + region-level enriched read)
;; =============================================================================

(defn raw-source
  "Literal file text, optionally sliced to a 1-based inclusive [start end] line
   region. Returns {:command 'read-file' :mode :raw :file :text :line-count
   :region} or {:error}. Pure except the slurp — the raw-source read mode carto
   otherwise lacks (standalone `;;` comments + exact whitespace are invisible to
   the form-level index).

   `max-lines` bounds a WHOLE-FILE read only: a file longer than it answers
   lines [1 max-lines] with :truncated? true and :next {:start-line :end-line},
   the next range of the same size. An explicit region is answered in full.
   nil or 0 reads the whole file."
  ([file region] (raw-source file region nil))
  ([file region max-lines]
   (let [text (rescue nil (slurp file))]
     (if (nil? text)
       {:command "read-file" :mode :raw :file file
        :error (str "Could not read " file)}
       (let [lines  (str/split-lines text)
             n      (count lines)
             [s e]  (when (and (vector? region) (= 2 (count region))) region)
             budget (when (and (not (and s e)) (integer? max-lines) (pos? max-lines))
                      (long max-lines))
             cut?   (boolean (and budget (< budget n)))
             [s e]  (if cut? [1 budget] [s e])
             sliced (if (and s e)
                      (let [s' (max 1 (long s)) e' (min n (long e))]
                        (if (<= s' e') (str/join "\n" (subvec (vec lines) (dec s') e')) ""))
                      text)]
         (cond-> {:command    "read-file"
                  :mode       :raw
                  :file       file
                  :line-count n
                  :region     (when (and s e) [s e])
                  :text       sliced}
           cut? (assoc :truncated? true
                       :next {:start-line (inc budget)
                              :end-line   (min n (* 2 budget))})))))))

;; =============================================================================
;; Deleted-file guard — the index outliving its source file
;; =============================================================================

(defn- file-deleted-result
  "Result err tagged :carto/file-deleted for an indexed file absent from disk.

   Built through the closed `carto-editing.errors` taxonomy when that tag is
   registered there, otherwise as the equivalent hive-dsl err — `carto-err`
   throws on a tag outside the closed set."
  [file scope]
  (let [tag  :carto/file-deleted
        data {:file file :scope scope :file-missing? true}]
    (if (cerr/carto-tag? tag)
      (cerr/carto-err tag data)
      (r/err tag (assoc data :carto/tag tag)))))

(defn- cold-read-payload
  "read-file payload for a file whose carto index holds zero forms.

   `file-missing?` true stamps :file-missing? and a synthesis :stale? true with
   an absent-from-disk summary; false keeps the cold-index 'run scan' summary."
  [file ns scope mode file-missing?]
  (cond-> {:command    "read-file"
           :file       file
           :ns         ns
           :scope      scope
           :mode       mode
           :form-count 0
           :forms      []
           :relations  {:inbound-callers [] :outbound-callees [] :implements []
                        :fan-in 0 :fan-out 0 :impacted-callers [] :impact-radius 0}
           :synthesis  (cond-> {:summary
                                (if file-missing?
                                  (str "File is ABSENT FROM DISK: " file
                                       " does not exist, and the carto index holds no"
                                       " forms for it. Nothing here is live code.")
                                  (str "No carto data for " (or ns file)
                                       ". If unscanned, run `carto scan` (or `carto sync`). "
                                       "If the file is on an extra source-root / `:carto "
                                       ":source-roots` (e.g. schemas/), confirm its forms are "
                                       "snippet-indexed (structural-grep) — they resolve by "
                                       "ns: + file: tag, not by path."))
                                :coupling :isolated :type-histogram {}
                                :public 0 :private 0 :hub-forms [] :decay? false}
                         file-missing? (assoc :stale? true))}
    file-missing? (assoc :file-missing? true)))

(defn read-file
  "Read a FILE through carto context-enrichment.

   Params: {:file str (abs path) :scope str :mode :auto|:full|:minimal|:raw
            :region [start end] | nil}

   :raw mode returns the literal file text (whole file or :region line-range) —
   the exact bytes, so standalone comments + whitespace + non-.clj files are
   visible; no KG enrichment, no budget/gate.

   Returns the build-read-file payload (see that fn). On a file with no carto
   data, returns {:form-count 0 :forms [] …} with a 'run scan' synthesis so the
   caller knows the map is cold rather than the file empty.

   Deleted-file guard: disk existence is probed BEFORE the collect. When `file`
   is absent, the indexed rows are still returned but the payload is stamped
   {:file-missing? true :index-ghost? true}, the synthesis carries :stale? true
   with an absent-from-disk summary, and a :carto/file-deleted Result is
   attached — an index tombstone is never served as live content.

   Budgeted + gated: the whole collect+assemble runs under `tool-budget-ms`
   inside an 8-permit gate; on timeout the caller gets {:truncated? true} with a
   :carto/budget-exhausted Result attached (surfaced by carto-editing-status)."
  [{:keys [file scope mode region max-lines]}]
  (let [mode (coerce-mode mode)]
    (cond
      (str/blank? file)
      {:command "read-file" :error "Provide 'file' — an absolute path to a Clojure source file"}

      (= mode :raw)
      (raw-source file region max-lines)

      :else
      (let [missing? (not (.exists (io/file file)))]
        (run-budgeted
         :carto-read-file
         (fn []
           (let [{:keys [ns forms incoming outgoing id->info docstrings]}
                 (collect-inputs file scope mode)]
             (if (empty? forms)
               (cerr/attach-result
                (cold-read-payload file ns scope mode missing?)
                (if missing?
                  (file-deleted-result file scope)
                  (cerr/carto-err :carto/no-carto {:file file :scope scope})))
               (let [region'   (when (and region (= 2 (count region))) (mapv long region))
                     memories  (when (= mode :full)
                                 (resolve-memories
                                  (merge-memory-candidates
                                   (candidate-memory-ids
                                    {:file-ids (set (map :id forms))
                                     :incoming incoming :outgoing outgoing
                                     :id->info id->info}
                                    (memory-cap mode))
                                   (collect-file-memory-ids file)
                                   (memory-cap mode))))
                     payload   (build-read-file
                                {:file file :ns ns :scope scope :mode mode
                                 :forms forms :incoming incoming :outgoing outgoing
                                 :id->info id->info :docstrings docstrings
                                 :region region' :memories memories
                                 :file-missing? missing?})]
                 (cerr/attach-result
                  payload
                  (if missing?
                    (file-deleted-result file scope)
                    (cerr/carto-ok {:file file :ns ns :form-count (:form-count payload)})))))))
         (cond-> {:command "read-file" :file file :scope scope :mode mode
                  :form-count 0 :forms [] :truncated? true}
           missing? (assoc :file-missing? true)))))))