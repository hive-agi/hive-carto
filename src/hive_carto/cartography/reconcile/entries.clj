;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.reconcile.entries
  "Retraction of stale carto form-index SNIPPET rows on sync.

   Leaf of the reconcile root (hive-carto.cartography.reconcile).
   Sibling: reconcile.edges (sweeps stale KG edges). Snippets live in the
   vectordb-facade :carto store; edges in the KG :carto slot — distinct
   backends, hence distinct leaves.

   Rationale + store topology (why qn snippets ghost after delete/rename,
   the ns:-vs-file: tag divergence, the delete-entry! primitive):
   an earlier design decision and the [CARTO-HCR] card."
  (:require [hive-dsl.result :as r]
            [hive-spi.log.ports :as log]
            [hive-carto.cartography.delete-batch :as delete-batch]
            [hive-carto.cartography.scan.cutoff :as scan-cutoff]))

(defn- resolve-fn [sym]
  (r/rescue nil (requiring-resolve sym)))

(defn- tag-value
  "Value carried by the first `prefix`-prefixed tag of a carto snippet, or nil."
  [^String prefix entry]
  (some (fn [t] (when (and (string? t) (.startsWith ^String t prefix))
                  (subs t (count prefix))))
        (:tags entry)))

(defn- entry-qn
  "Extract the qualified name from a carto snippet's `qn:` tag, or nil."
  [entry]
  (tag-value "qn:" entry))

(defn- entry-file
  "Extract the source file path from a carto snippet's `file:` tag, or nil."
  [entry]
  (tag-value "file:" entry))

(defn- entry-ns
  "Extract the namespace from a carto snippet's `ns:` tag, or nil."
  [entry]
  (tag-value "ns:" entry))

(def ^:dynamic *snippet-bridge-port*
  "Optional snippet-store bridge for isolated in-memory indexes. Production
   resolves the registered vector store when this port is nil."
  nil)

(defn snippet-bridges
  "Live snippet-store bridges, or nil when unavailable (FOSS-only / test
   stubs). Keys: :query-by-tags (tags pid -> [entry]), :delete! (id -> _),
   :file->ns (path -> ns-string)."
  []
  (or *snippet-bridge-port*
      (let [query  (resolve-fn 'hive-carto.carto-editing.bridges/query-memory)
            delete (resolve-fn 'hive-carto.cartography.vectordb-facade/delete-entry!)
            many   (resolve-fn 'hive-carto.cartography.vectordb-facade/delete-entries!)
            f->ns  (resolve-fn 'hive-carto.carto-editing.bridges/file-path->ns-name)]
        (when (and query delete f->ns)
          (cond-> {:query-by-tags (fn [tags pid] (query tags pid :limit 500
                                                        :include-content? false
                                                        :output-fields [:id :tags]))
                   :delete!       (fn [id] (delete id))
                   :file->ns      (fn [file] (f->ns file))}
            many (assoc :delete-many! (fn [ids] (many ids))))))))

(defn- ns-of-file
  "Namespace owning `file`: the pure path derivation (`:file->ns`) first, then
   the `ns:` tag of the snippet rows already indexed under `file:<file>`.
   The fallback answers for a file outside the derivable source roots, whose
   rows carry provenance the path cannot reproduce. nil when neither answers.
   Best-effort + non-throwing."
  [bridges project-id file]
  (or (when-let [f->ns (:file->ns bridges)]
        (r/rescue nil (f->ns file)))
      (when-let [query-by-tags (:query-by-tags bridges)]
        (r/rescue nil
          (some-> (query-by-tags ["carto" (str "file:" file)] project-id)
                  first
                  entry-ns)))))

(defn file-ns
  "The ns `retract-file-snippets!` will retract `file`'s rows under, derived
   exactly as it derives it (`ns-of-file`: the path first, then the `ns:` tag
   of the rows indexed under the file). A caller that plans a retraction
   (`universe/reap-foreign-files!`) must decide on this same ns, or the plan
   and the retraction disagree on which rows the owner check guards. nil when
   neither answers or no bridges are live. Best-effort + non-throwing."
  ([project-id file] (file-ns project-id file (snippet-bridges)))
  ([project-id file bridges]
   (when bridges (ns-of-file bridges project-id file))))

(defn retract-stale-by-ns!
  "Core retraction: for each `[ns spec]` in `ns->keep`, query `[carto ns:<ns>]`
   and delete stale snippets. `spec` is EITHER a qn-set #{qn…} — sweep EVERY
   file of the ns (correct for a full scan, whose keep holds all dialect files'
   qns) — OR a map {:qns #{qn…} :files #{path…}} that SCOPES the sweep to the
   rescanned file(s), so a sibling dialect file of the same ns (foo.clj vs
   foo.cljs) is left untouched. A row is retracted when it is in scope and its
   qn ∉ :qns; `:qns` #{} ⇒ retract the whole (scoped) set. `ns:` is the only tag
   both write paths share, so the query is ns-keyed and the file filter narrows
   it. Each ns's victims go to the store in ONE delete call
   (`delete-batch/delete-all!`, through the bridges' :delete-many! when
   present). Best-effort + non-throwing.
   Returns {:retracted N :retracted-ids [id …]} or
   {:retracted 0 :reason :snippet-store-unavailable}."
  ([project-id ns->keep] (retract-stale-by-ns! project-id ns->keep (snippet-bridges)))
  ([project-id ns->keep bridges]
   (let [{:keys [query-by-tags delete!]} bridges]
     (if (or (nil? bridges) (nil? query-by-tags) (nil? delete!))
       {:retracted 0 :reason :snippet-store-unavailable}
       (try
         (reduce
          (fn [acc [ns-name spec]]
            (let [keepset  (set (if (map? spec) (:qns spec) spec))
                  files    (when (map? spec) (:files spec))
                  rows     (when ns-name (query-by-tags ["carto" (str "ns:" ns-name)] project-id))
                  ;; A row minted without a `file:` tag carries no provenance to
                  ;; scope by. On a whole-file deletion (empty keepset) it is
                  ;; swept with the rest of the ns; on a modified-file rescan it
                  ;; is left alone, since it may belong to a sibling dialect file
                  ;; that was not rescanned.
                  in-scope (if (seq files)
                             (filter (fn [row]
                                       (let [f (entry-file row)]
                                         (or (contains? files f)
                                             (and (nil? f) (empty? keepset)))))
                                     rows)
                             rows)
                  victims  (remove #(contains? keepset (entry-qn %)) in-scope)]
              (when (seq victims)
                (log/debug "carto/reconcile.entries: retracting" (count victims)
                           "stale snippet(s) for" ns-name))
              (let [{:keys [deleted-ids failed]}
                    (delete-batch/delete-all! bridges (map :id victims))]
                (cond-> (-> acc
                            (update :retracted + (count deleted-ids))
                            (update :retracted-ids into deleted-ids))
                  (seq failed) (assoc :reason :snippet-delete-failed)))))
          {:retracted 0 :retracted-ids []}
          ns->keep)
         (catch Exception _
           {:retracted 0 :retracted-ids [] :reason :snippet-query-failed}))))))

(defn retract-file-snippets!
  "File-keyed retraction: `file->keep-qns` is {file-path -> #{qn-to-keep …}}.
   Derives each file's ns via `ns-of-file` — `:file->ns`, falling back to the
   `file:` tag already on the indexed rows — and delegates to
   `retract-stale-by-ns!`. Whole-file deletion passes `#{}` (retract all);
   a modified file passes its current outline qns (retract vanished forms).
   A file neither derivation names is skipped. Best-effort.

   A whole-file deletion also drops the file's early-cutoff checkpoint
   (`scan.cutoff/forget-files!`), whatever the store answers: identical
   bytes coming back must project again, never be cut off against the
   projection this removed. Every reap of `scan.reap` and the sync's removal
   of missing files reach it through `sweep-deleted-files!`.
   `bridges` injectable for tests (default: `snippet-bridges`)."
  ([project-id file->keep-qns] (retract-file-snippets! project-id file->keep-qns (snippet-bridges)))
  ([project-id file->keep-qns bridges]
   (scan-cutoff/forget-files! (keep (fn [[f keep]] (when (empty? keep) f)) file->keep-qns))
   (if (or (nil? bridges) (nil? (:file->ns bridges)))
     {:retracted 0 :reason :snippet-store-unavailable}
     (let [missing (atom [])
           ns->keep
           (reduce (fn [m [f keep]]
                     (if-let [ns-name (ns-of-file bridges project-id f)]
                       (-> m
                           (update-in [ns-name :qns] (fnil into #{}) keep)
                           (update-in [ns-name :files] (fnil conj #{}) f))
                       (do (swap! missing conj f) m)))
                   {} file->keep-qns)
           result (retract-stale-by-ns! project-id ns->keep bridges)]
       (cond-> result
         (seq @missing) (assoc :reason :file-namespace-unresolved
                               :uncertified-files @missing))))))

(defn sweep-deleted-files!
  "Whole-file retraction: retract ALL carto snippet rows for each file in
   `deleted-files` (their ns's forms are gone). Convenience over
   `retract-file-snippets!` with `keep-qns = #{}`. Best-effort."
  ([project-id deleted-files] (sweep-deleted-files! project-id deleted-files (snippet-bridges)))
  ([project-id deleted-files bridges]
   (retract-file-snippets! project-id
                           (into {} (map (fn [f] [f #{}])) deleted-files)
                           bridges)))