;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.edge
  "Pure KG-edge promoters for the scan pipeline: the transact chunk size,
   the edge-map -> KG entity projection, and the call-graph edge collector.
   No IO, no state."
  (:require [hive-carto.cartography.identity :as cid]
            [hive-carto.cartography.scan.paths :as paths]
            [malli.core :as m]))

(def ^:const kg-edge-chunk-size
  "Maximum edges per transact-sync! call inside batch-add-kg-edges!.
   Public: used by scan."
  500)

(defn ->kg-edge-tx
  "Project one edge-map into a KG entity-map. :kg-edge/id is deterministic on
   (from, to, relation, scope, source-type), or on that tuple plus a complete
   source coordinate, via cid's canonical identity functions.

   :has-schema edges (SCHEMA-AA-5) carry the attached-schema satellite payload
   (:schema-text/:schema-head/:schema-subject) through onto the entity so a
   fn's contract is recoverable straight from the graph; the keys are optional,
   so every other edge family projects byte-identically to before."
  [now scope em]
  (let [source-type (get em :source-type :automated)
        occurrence  (when (and (string? (:file em))
                               (integer? (:line em))
                               (integer? (:col em)))
                      (select-keys em [:file :line :col]))
        edge-id     (if occurrence
                      (cid/canonical-occurrence-edge-id
                       (:from em) (:to em) (:relation em) scope source-type occurrence)
                      (cid/canonical-edge-id
                       (:from em) (:to em) (:relation em) scope source-type))]
    (cond-> {:kg-edge/id            edge-id
             :kg-edge/from          (:from em)
             :kg-edge/to            (:to em)
             :kg-edge/relation      (:relation em)
             :kg-edge/scope         scope
             :kg-edge/confidence    (get em :confidence 0.9)
             :kg-edge/source-type   source-type
             :kg-edge/created-by    "cartography"
             :kg-edge/created-at    now
             :kg-edge/last-verified now}
      (:schema-text em)    (assoc :kg-edge/schema-text    (:schema-text em))
      (:schema-head em)    (assoc :kg-edge/schema-head    (:schema-head em))
      (:schema-subject em) (assoc :kg-edge/schema-subject (:schema-subject em))
      (some? (:file em))   (assoc :kg-edge/file           (:file em))
      (some? (:line em))   (assoc :kg-edge/line           (:line em))
      (some? (:col em))    (assoc :kg-edge/col            (:col em)))))

(defn collect-call-edges
  "Collect :depends-on KG edge maps from the LSP call-graph. Complete
   :file/:line/:col coordinates ride through unchanged, making each call site
   independently persistable. Pure — no IO."
  [call-graph name->id]
  (reduce
   (fn [edges edge]
     (let [caller (str (:caller-ns edge) "/" (:caller-fn edge))
           callee (str (:callee-ns edge) "/" (:callee-fn edge))
           c-id   (get name->id caller)
           e-id   (get name->id callee)]
       (if (and c-id e-id (not= c-id e-id))
         (conj edges (cond-> {:from c-id :to e-id :relation :depends-on
                              :source-type :automated :confidence 0.95}
                       (some? (:file edge)) (assoc :file (:file edge))
                       (some? (:line edge)) (assoc :line (:line edge))
                       (some? (:col edge)) (assoc :col (:col edge))))
         edges)))
   []
   call-graph))

(defn normalize-call-graph
  "Canonicalize LSP call-site coordinates before the pure edge collector.

   The sidecar reports `:row` and `file:///workspace/...`; Carto facts use
   `:line` and host paths. `remap` is injected by the scan composition root,
   keeping this translation pure and making occurrence identity agree with the
   live refs analyzer. Existing canonical :file/:line/:col values win."
  [call-graph remap]
  (mapv (fn [edge]
          (let [raw-file (:file edge)
                file     (when (string? raw-file)
                           (remap (paths/file-uri->path raw-file)))
                line     (or (:line edge) (:row edge))
                col      (or (:col edge) (:column edge))]
            (cond-> edge
              file             (assoc :file file)
              (integer? line)  (assoc :line line)
              (integer? col)   (assoc :col col))))
        call-graph))

(defn retain-call-graph-files
  "Keep only normalized call rows physically sourced by `files`.

   Incremental scans must never promote the full sidecar graph after asking
   clj-kondo to analyze only a changed-file subset: doing so would manufacture
   new no-column aggregates for every unselected file. A row without a known
   source file is deliberately excluded here; the next full scan remains its
   authoritative reconciliation path. Pure."
  [call-graph files]
  (let [file-set (set files)]
    (into [] (filter #(contains? file-set (:file %))) call-graph)))

(defn- call-site-key
  "Semantic + source-line join key shared by normalized LSP edges and
   clj-kondo var-usages. A column deliberately does NOT participate: the LSP
   sidecar lacks it, while kondo supplies one exact occurrence per column."
  [{:keys [caller-ns caller-fn callee-ns callee-fn file line]}]
  (when (and caller-ns caller-fn callee-ns callee-fn
             (string? file) (integer? line))
    [(str caller-ns) (str caller-fn)
     (str callee-ns) (str callee-fn)
     file line]))

(defn- usage-call-site-key
  "Project one clj-kondo var-usage into the same join key as `call-site-key`.
   Kondo runs against host files, but accepts a file URI defensively so both
   analyzers still meet in Carto's canonical path vocabulary."
  [{:keys [from from-var to name filename row]}]
  (when (and from from-var to name
             (string? filename) (integer? row))
    [(str from) (str from-var)
     (str to) (str name)
     (paths/file-uri->path filename) row]))

(defn union-call-graph
  "Pure. `base` edges, then every edge of `extra` whose call site `base` does
   not already carry, joined on `call-site-key`. `base` wins a collision, so
   this can only ADD occurrences — never reclassify or drop one.

   The two analysis providers see different things. clojure-lsp attributes a
   usage to the var that encloses it and DROPS a usage it cannot attribute, so
   a call inside a defmethod body reaches a full scan only through the
   macroexpand overlay — confidence 0.85, and only for a namespace already
   loaded in the scanning JVM. clj-kondo plus outline-span attribution produces
   that same edge statically. Unioning keeps clojure-lsp's var-defs and
   cross-project resolution while recovering the bodies it cannot see, and the
   base-wins rule is what stops a full scan DOWNGRADING an edge an incremental
   sync established.

   An edge `call-site-key` cannot key is kept and never deduped: an unknown
   identity must not silently collapse two edges into one."
  [base extra]
  (if (empty? extra)
    (vec base)
    (let [seen  (into #{} (keep call-site-key) base)
          taken (volatile! #{})]
      (into (vec base)
            (filter (fn [e]
                      (if-let [k (call-site-key e)]
                        (when-not (or (contains? seen k) (contains? @taken k))
                          (vswap! taken conj k)
                          true)
                        true)))
            extra))))

(defn- occurrence-key
  "Identity for a promoted LSP edge after optional kondo enrichment. Repeated
   sidecar rows are one logical aggregate when unlocated; exact call-sites are
   distinct by column."
  [{:keys [caller-ns caller-fn callee-ns callee-fn file line col]}]
  [(str caller-ns) (str caller-fn)
   (str callee-ns) (str callee-fn)
   file line col])

(defn complete-occurrence?
  "True when an edge owns a complete Carto source coordinate. This is the
   threshold for minting an occurrence identity or safely superseding an old
   aggregate edge; partial coordinates remain aggregate facts."
  [{:keys [file line col]}]
  (and (string? file) (integer? line) (integer? col)))

(defn needs-location-enrichment?
  "True when at least one normalized LSP call is a source-located aggregate
   (file + line) but lacks an exact column. Lets scan skip clj-kondo entirely
   when its sidecar already supplied call-site coordinates."
  [call-graph]
  (boolean
   (some (fn [{:keys [file line] :as edge}]
           (and (string? file) (integer? line)
                (not (complete-occurrence? edge))))
         call-graph)))

(defn enrich-call-graph-locations
  "Enrich normalized LSP call edges with exact clj-kondo call-site columns.

   Both analyzers must agree on caller, callee, canonical file, and source line.
   For that proven join, one kondo usage becomes one exact occurrence edge; a
   repeated LSP aggregate row is coalesced, not multiplied. LSP rows with no
   matching kondo usage survive unchanged, preserving genuinely unlocated
   sources instead of inventing a column or deleting their relation.

   Pure: callers supply already-normalized LSP rows and raw kondo
   `:var-usages`."
  [call-graph var-usages]
  (let [usage-index (reduce (fn [idx usage]
                              (let [k (usage-call-site-key usage)
                                    c (:col usage)]
                                (if (and k (integer? c))
                                  (update idx k (fnil conj []) usage)
                                  idx)))
                            {}
                            var-usages)]
    (loop [remaining call-graph
           seen      #{}
           enriched  []]
      (if-let [edge (first remaining)]
        (let [matches    (when-not (integer? (:col edge))
                           (get usage-index (call-site-key edge)))
              candidates (if (seq matches)
                           (map #(assoc edge :col (:col %))
                                (sort-by :col matches))
                           [edge])
              [seen enriched]
              (reduce (fn [[seen* out] candidate]
                        (let [k (occurrence-key candidate)]
                          (if (contains? seen* k)
                            [seen* out]
                            [(conj seen* k) (conj out candidate)])))
                      [seen enriched]
                      candidates)]
          (recur (next remaining) seen enriched))
        enriched))))

(defn superseded-aggregate-edge-ids
  "Return old coordinate-less edge ids made redundant by one collected batch.

   A structural tuple is safe to migrate only when it contains at least one
   exact occurrence AND no current unlocated sibling. That conservative rule
   keeps an aggregate edge whenever the LSP/Kondo join could not locate every
   source occurrence. Returned ids are legacy `canonical-edge-id` values, never
   occurrence ids, so callers can retract only the superseded representation.
   Pure; actual retraction belongs to reconcile.edges after a complete write."
  [scope edge-maps]
  (->> edge-maps
       (group-by (fn [{:keys [from to relation source-type]}]
                   [from to relation (or source-type :automated)]))
       (keep (fn [[[from to relation source-type] siblings]]
               (when (and (some complete-occurrence? siblings)
                          (every? complete-occurrence? siblings))
                 (cid/canonical-edge-id from to relation scope source-type))))
       sort
       vec))

(defn- source-located?
  "True for an aggregate that at least names its source line. Such a row can
   be reconciled against an exact successor without guessing a location; a
   fully coordinate-less aggregate cannot."
  [{:keys [file line]}]
  (and (string? file) (integer? line)))

(defn- located-aggregate-selector
  "Stable fact key for a source-located aggregate migration.

   `:from` is intentionally absent. A fresh scan can mint a replacement
   snippet id for the same enclosing definition while an old duplicate id still
   owns its aggregate edge. The source target + provenance + physical line are
   the common fact; requiring the old node id would leave exactly that stale
   duplicate behind."
  [{:keys [to relation source-type file line]}]
  {:to          to
   :relation    relation
   :source-type (or source-type :automated)
   :file        file
   :line        line})

(defn superseded-located-aggregate-selectors
  "Return safe source-line selectors for migrating legacy partial aggregates.

   Unlike `superseded-aggregate-edge-ids`, this handles a legacy edge whose
   `:from` snippet id was replaced by a fresh scan. A selector is emitted only
   when every CURRENT LSP fact for its target/relation/provenance/source-line
   has an exact column. Reconcile then retracts only a stored row with that
   same source line and NO column. Fully unlocated aggregate facts have no
   selector and are never deleted here.

   Pure; retraction belongs to `reconcile.edges` after the complete-write gate."
  [edge-maps]
  (->> edge-maps
       (filter source-located?)
       (group-by located-aggregate-selector)
       (keep (fn [[selector siblings]]
               (when (and (some complete-occurrence? siblings)
                          (every? complete-occurrence? siblings))
                 selector)))
       (sort-by (juxt :to :relation :source-type :file :line))
       vec))

(defn collect-edn-edges
  "Collect EDN containment (:contains) + config->code reference (:depends-on) KG
   edge maps from parsed EDN trees. Pure — no IO.

   `edn-trees` is a seq of {:ns-name str :containment [[parent child]...]
   :refs [[owner-key-name target-qn]...]} (per-file, from
   structural.parse.edn/parse-edn-tree). `name->id` is scan's
   {qualified-name -> entry-id}. Node qns are (str ns-name \"/\" name).

   Containment endpoints (both EDN nodes indexed this run) resolve within
   `name->id`; reference targets resolve only when the code qn is in scope this
   scan (Maven coords / unknown refs self-filter on the miss). Drops any edge
   whose endpoint is absent or is a self-loop.

   :contains carries :source-type :edn-structural (conf 1.0) and is kept OUT of
   :depends-on caller/callee views; config->code refs reuse :depends-on
   (:source-type :edn-reference, conf 0.8) so they surface under carto_callers
   of the referenced code node."
  [edn-trees name->id]
  (reduce
   (fn [edges {:keys [ns-name containment refs]}]
     (let [qn  (fn [nm] (str ns-name "/" nm))
           es  (reduce
                (fn [acc [p c]]
                  (let [pid (name->id (qn p))
                        cid (name->id (qn c))]
                    (if (and pid cid (not= pid cid))
                      (conj acc {:from pid :to cid :relation :contains
                                 :source-type :edn-structural :confidence 1.0})
                      acc)))
                edges containment)]
       (reduce
        (fn [acc [owner target]]
          (let [fid (name->id (qn owner))
                tid (name->id target)]
            (if (and fid tid (not= fid tid))
              (conj acc {:from fid :to tid :relation :depends-on
                         :source-type :edn-reference :confidence 0.8})
              acc)))
        es refs)))
   []
   edn-trees))

(def JavaDate
  "java.util.Date timestamp threaded onto KG entities."
  [:fn #(instance? java.util.Date %)])

(def NameToId
  "Scan resolution index: qualified-name -> KG entry-id."
  [:map-of :string :string])

(def EdgeMap
  "Edge candidate consumed by ->kg-edge-tx; :from/:to are KG entry-ids.
   :source-type defaults to :automated, :confidence to 0.9; :schema-* keys
   ride only on :has-schema edges. Complete :file/:line/:col triples mint an
   occurrence-distinct edge id."
  [:map
   [:from :string]
   [:to :string]
   [:relation :keyword]
   [:source-type {:optional true} :keyword]
   [:confidence {:optional true} number?]
   [:schema-text {:optional true} :string]
   [:schema-head {:optional true} :string]
   [:schema-subject {:optional true} :string]
   [:file {:optional true} :string]
   [:line {:optional true} :int]
   [:col {:optional true} :int]
   [:row {:optional true} :int]
   [:column {:optional true} :int]])

(def KgEdgeTx
  "KG entity projection of one EdgeMap."
  [:map {:closed true}
   [:kg-edge/id :string]
   [:kg-edge/from :string]
   [:kg-edge/to :string]
   [:kg-edge/relation :keyword]
   [:kg-edge/scope :string]
   [:kg-edge/confidence number?]
   [:kg-edge/source-type :keyword]
   [:kg-edge/created-by :string]
   [:kg-edge/created-at JavaDate]
   [:kg-edge/last-verified JavaDate]
   [:kg-edge/schema-text {:optional true} :string]
   [:kg-edge/schema-head {:optional true} :string]
   [:kg-edge/schema-subject {:optional true} :string]
   [:kg-edge/file {:optional true} :string]
   [:kg-edge/line {:optional true} :int]
   [:kg-edge/col {:optional true} :int]])

(def CallGraphEdge
  "LSP call-graph edge (lsp-mcp.analysis/extract-call-graph); ns/fn segments
   arrive as symbols from the analyzer or as strings off the wire."
  [:map
   [:caller-ns [:or :symbol :string]]
   [:caller-fn [:or :symbol :string]]
   [:callee-ns [:or :symbol :string]]
   [:callee-fn [:or :symbol :string]]
   [:file {:optional true} :string]
   [:line {:optional true} :int]
   [:col {:optional true} :int]])

(def EdnTree
  "Per-file parsed EDN tree slice (scan.discovery/edn-trees)."
  [:map
   [:ns-name :string]
   [:containment [:sequential [:tuple :string :string]]]
   [:refs [:sequential [:tuple :string :string]]]])

(def CollectedEdge
  "Edge map emitted by the pure collectors, ready for ->kg-edge-tx."
  [:map {:closed true}
   [:from :string]
   [:to :string]
   [:relation [:enum :depends-on :contains :def-alias]]
   [:source-type [:enum :automated :edn-structural :edn-reference :protocol-structural]]
   [:confidence number?]
   [:file {:optional true} :string]
   [:line {:optional true} :int]
   [:col {:optional true} :int]])

(m/=> ->kg-edge-tx [:=> [:cat JavaDate :string EdgeMap] KgEdgeTx])

(m/=> collect-call-edges [:=> [:cat [:sequential CallGraphEdge] NameToId] [:vector CollectedEdge]])

(m/=> collect-edn-edges [:=> [:cat [:sequential EdnTree] NameToId] [:vector CollectedEdge]])
