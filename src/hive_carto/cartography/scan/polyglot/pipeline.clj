;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.polyglot.pipeline
  "CPPB pipeline for the polyglot scan surface.

     Collect   analyzer reads (effectful leaves) + the pure seed config
     Promote   rows -> outlines -> carto entries; rows -> LangEdges
     Pipeline  pure orchestration, Result-threaded
     Boundary  index-then-analyze, and the projection carto's scan consumes

   Edges leave here as LangEdges: turning them into `scan.edge/EdgeMap` needs
   the qn->entry-id map, which only exists after the scan has indexed them."
  (:require [hive-cppb.core :refer [defcollector defpromoter defpipeline defboundary]]
            [hive-dsl.result :as r]
            [hive-carto.cartography.scan.polyglot.ports :as ports]
            [hive-carto.cartography.scan.polyglot.promote :as promote]
            [hive-carto.cartography.scan.polyglot.schema :as schema]
            [hive-carto.cartography.scan.polyglot.timing :as timing]
            [hive-carto.cartography.worktree :as wt]
            [hive-carto.cartography.members :as members]
            [malli.core :as m]))

;; ---------------------------------------------------------------- Collect

(defcollector collect-context
  "Echo the pure configuration the promoters need. Collectors are independent,
   so seed config travels through the accumulator, never between collectors.

   `:only-files` (a set of absolute or root-relative paths, or nil) is the
   store-side restriction: the provider still reads its whole module, since a
   compiler front end cannot type-check one file alone, but only the outlines
   of these files are promoted, embedded, hashed and reaped.

   `:member-roots` ([MemberRoot] or dir strings) are the nested projects
   under `root`. Their files are dropped before promotion for the same reason
   `:only-files` narrows: the engine reads the module, the STORE keeps only
   what belongs to this scope.

   `:universe-fn` (fn [root rel-files] -> admitted subset), or nil to admit
   every file, is the scope universe: what the repository tracks. A language
   tier reads its module through its own build, which resolves git-ignored
   vendor trees (`zig-pkg/`) the repository deliberately does not own; only
   the outlines it admits are promoted and embedded."
  [{:keys [analyzer root lang-fn index-warnings only-files member-roots universe-fn]}]
  (r/ok {:spec           (ports/-row-spec analyzer)
         :provider       (ports/-provider-id analyzer)
         :root           (or root "")
         :lang-fn        (or lang-fn promote/path->lang)
         :only-files     (some-> only-files set)
         :member-roots   (vec member-roots)
         :universe-fn    universe-fn
         :index-warnings (vec index-warnings)}))

(defcollector collect-nodes
  "Definition rows from the analyzer. Effectful leaf.

   An empty read is a FAILURE when the engine's own index reports definitions.
   Zero rows and a full graph are the same value to everything downstream —
   no forms, no entries, and every edge dropped as unresolvable — so the scan
   would report a healthy empty repository. The engine's node count is the
   only thing that can tell those two apart, and it is asked here."
  [{:keys [analyzer handle index-nodes]}]
  (let [rows (ports/-nodes analyzer handle)]
    (cond
      (ports/error? rows)
      (r/err :polyglot/nodes-failed rows)

      (and (empty? rows) (pos? (or index-nodes 0)))
      (r/err :polyglot/nodes-empty
             {:index-nodes index-nodes
              :message     (str "engine reports " index-nodes
                                " nodes but the node read returned none — "
                                "response shape or query mismatch, not an empty repository")})

      :else (r/ok rows))))

(defcollector collect-edges
  "Relation rows from the analyzer. Effectful leaf.

   Normalizes the port's `{:rows :skipped}` answer, and accepts a bare
   sequential for an implementation that has no per-type failure to report."
  [{:keys [analyzer handle]}]
  (let [res (ports/-edges analyzer handle)]
    (cond
      (ports/error? res) (r/err :polyglot/edges-failed res)
      (map? res)         (r/ok {:rows    (vec (:rows res))
                                :skipped (vec (:skipped res))})
      :else              (r/ok {:rows (vec res) :skipped []}))))

;; ---------------------------------------------------------------- Promote

(defn select-outlines
  "Restrict `outlines` (whose `:file` is root-relative) to the members of
   `only-files`; nil `only-files` keeps them all. Pure."
  [root only-files outlines]
  (if (nil? only-files)
    outlines
    (let [keep (set (wt/select-only root only-files (map :file outlines)))]
      (filterv #(contains? keep (:file %)) outlines))))

(defn drop-member-outlines
  "Remove the outlines whose file lies under one of `member-roots`. Pure.

   A member is a nested project with its own scope. Keeping its outlines here
   would file them under THIS scope with a qn relative to THIS root — the
   collision that gave five services one `internal.domain.ports` address."
  [root member-roots outlines]
  (members/outside-members root member-roots :file outlines))

(defn select-universe
  "Keep the outlines whose root-relative `:file` `universe-fn` admits; a nil
   `universe-fn` keeps them all. `universe-fn` is asked ONCE, with every
   distinct outlined file, so a git-backed universe costs one oracle call."
  [root universe-fn outlines]
  (if (or (nil? universe-fn) (empty? outlines))
    outlines
    (let [admitted (set (universe-fn root (into [] (comp (map :file) (distinct)) outlines)))]
      (filterv #(contains? admitted (:file %)) outlines))))

(defpromoter promote-outlines
  "Node rows -> [LangOutline], restricted to `:only-files` when the context
   names them, never holding a member project's file, and never holding a
   file outside the scope universe (`:universe-fn`)."
  [data]
  (let [{:keys [spec root lang-fn only-files member-roots universe-fn]} (:collect-context data)]
    (r/ok (assoc data :outlines
                 (->> (promote/rows->outlines spec root lang-fn (:collect-nodes data))
                      (select-outlines root only-files)
                      (drop-member-outlines root member-roots)
                      (select-universe root universe-fn))))))

(defpromoter promote-entries
  "[LangOutline] -> {carto-qn -> carto entry}."
  [data]
  (r/ok (assoc data :entries (promote/outlines->entries (:outlines data)))))

(defpromoter promote-edges
  "Edge rows -> [LangEdge], endpoints resolved to carto addresses.

   The resolution table is the definitions PLUS the alias rows — provider
   addresses that are edge endpoints without being definitions. Definitions
   win a collision: an alias only ever stands in for something carto has no
   form of its own for. Each source provider ID also selects its own file so
   the occurrence line cannot inherit the callee's definition path."
  [data]
  (let [{:keys [spec root]} (:collect-context data)
        outlines (:outlines data)
        nodes    (:collect-nodes data)
        pqn->qn  (merge (promote/alias-qns spec root nodes outlines)
                        (promote/provider-qn->qn outlines))
        pqn->file (promote/provider-qn->file spec root nodes pqn->qn)]
    (r/ok (assoc data :lang-edges
                 (promote/rows->edges spec pqn->qn pqn->file
                                      (:rows (:collect-edges data)))))))

(defpromoter promote-scan
  "Assemble and validate the PolyglotScan value object.

   A relation read the engine refused becomes a WARNING on the scan. It is the
   difference between `carto has no INHERITS edges for this repo` and `carto
   could not read them`, and only the warning can tell a reader which one
   happened. The warning names the source LABEL as well as the type-set,
   because a read is refused per anchor: the same relation can land for one
   label and be refused for another.

   A provider's own indexing warnings come first: they explain the rows
   before the relations.

   `:status` is stamped from what the read actually produced, exhaustively over
   the success arm of `provider-statuses`: no outline is `:absent` (the scope
   held nothing for this provider — a legitimately empty read, NOT a blind
   one; a blind read errored upstream and never reaches here), a refused edge
   read is `:refused` (partial), anything else is `:ok`. The `:crashed` member
   is minted only on the degrade path in `->scan`, never here."
  [data]
  (let [{:keys [provider index-warnings]} (:collect-context data)
        outlines (:outlines data)
        skipped  (:skipped (:collect-edges data))
        status   (cond
                   (empty? outlines) :absent
                   (seq skipped)     :refused
                   :else             :ok)
        scan     {:provider   provider
                  :status     status
                  :outlines   outlines
                  :entries    (:entries data)
                  :edges      (:lang-edges data)
                  :languages  (into #{} (map :lang) outlines)
                  :warnings   (into (vec index-warnings)
                                    (map (fn [{:keys [type label reason]}]
                                           (str "relation " type
                                                (when label (str " from " label))
                                                " not read: " reason)))
                                    skipped)}]
    (if (schema/valid-scan? scan)
      (r/ok scan)
      (r/err :polyglot/invalid-scan {:explain (schema/explain-scan scan)}))))

;; --------------------------------------------------------------- Pipeline

(defpipeline analyze
  [_seed]
  :doc "Seed {:analyzer :handle :root :lang-fn} -> Result<PolyglotScan>."
  :collectors [collect-context collect-nodes collect-edges]
  :promoters  [promote-outlines promote-entries promote-edges promote-scan])

;; --------------------------------------------------------------- Boundary

(defn analyze-project!
  "Boundary: make the provider's index current, then run the pipeline.

   Input:  analyzer (IPolyglotAnalyzer), project-dir str,
           opts {:root str? :lang-fn fn? :mode str? :name str?
                 :only-files set? :member-roots coll? :universe-fn fn?}
   Output: Result<PolyglotScan>

   `:index-nodes` carries the engine's own definition count into the pipeline
   so `collect-nodes` can tell an empty repository from an unread one, and
   `:index-warnings` carries whatever the provider had to say about its own
   pass (a package that did not type-check, a dependency it could not
   resolve) so the scan report names it.

   The analyzer is wrapped in a timing decorator, so a successful scan carries
   `:timings` {:index-ms :nodes-ms :edges-ms :analyze-ms}. Wrapping is
   idempotent: an already-timed analyzer is passed through, never re-wrapped.

   `:progress-fn` in `opts` is called with each phase keyword as it is entered.
   It rides on the same decorator as the timings so the two cannot disagree
   about what a phase is called."
  ([analyzer project-dir] (analyze-project! analyzer project-dir {}))
  ([analyzer project-dir {:keys [root lang-fn progress-fn only-files member-roots universe-fn] :as opts}]
   (let [a   (timing/->timed analyzer progress-fn)
         t0  (System/nanoTime)
         idx (ports/-ensure-index! a project-dir opts)]
     (if (ports/error? idx)
       (r/err :polyglot/index-failed idx)
       (r/let-ok [scan (analyze {:analyzer       a
                                 :handle         (:handle idx)
                                 :index-nodes    (:nodes idx)
                                 :index-warnings (vec (:warnings idx))
                                 :root           (or root project-dir)
                                 :only-files     only-files
                                 :member-roots   member-roots
                                 :universe-fn    universe-fn
                                 :lang-fn        lang-fn})]
         (r/ok (assoc scan :timings
                      (assoc (timing/snapshot a)
                             :analyze-ms (timing/ms-since t0)))))))))

(defboundary ->scan
  [_result]
  :doc "Result<PolyglotScan> -> a plain scan map. A failure degrades to an
   empty scan carrying the reason, never to a throw. The degrade path stamps
   `:status :crashed` and keeps the provider's error VALUE under `:reason`
   (pr-str'd), so a crashed provider is a first-class status the index path
   surfaces — not a stack trace parsed out of `:warnings` after the fact."
  :on-success value
  :on-failure {:provider  nil
               :status    :crashed
               :reason    (pr-str error)
               :outlines  []
               :entries   {}
               :edges     []
               :languages #{}
               :warnings  [(pr-str error)]})

(defn carto-edges
  "PolyglotScan + {carto-qn -> entry-id} -> [scan.edge/EdgeMap]. Pure."
  [{:keys [provider edges]} qn->id]
  (promote/lang-edges->carto-edges (or provider :polyglot) qn->id edges))

;; =============================================================================
;; Contracts (malli)
;; =============================================================================

(m/=> analyze-project!
      [:function
       [:=> [:cat [:fn ports/analyzer?] :string] :any]
       [:=> [:cat [:fn ports/analyzer?] :string :map] :any]])

(m/=> carto-edges
      [:=> [:cat schema/PolyglotScan [:map-of :string :string]]
       [:sequential schema/CartoEdge]])
