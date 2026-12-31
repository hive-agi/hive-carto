;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.update-callers
  "Propagate a namespace extraction to every caller's :require declaration.

   Given a set of qualified names that have moved from `source-ns` to
   `target-ns`, update each caller file's ns form so that:

   - `[target-ns :as target-alias]` is present in :require (idempotent —
     `structural/ns-edit :add-require` already no-ops on match).
   - Optionally, when a caller no longer references anything in
     `source-ns` outside `moved-qns` (i.e. all its :depends-on edges into
     source-ns are subsumed by the moved set), `source-ns` is removed
     from :require.

   Design (composes W1 primitives)
   -------------------------------
   1. `cq/compute-cut-edges` — returns :inbound edges + :callers-to-update
      namespace set for `moved-qns`.
   2. Per caller ns, resolve `ns -> absolute file` via `file-ops`
      (no KG dependency; pure ns-path heuristic).
   3. Per caller ns, a lazy KG probe (`caller-still-uses-source?`) checks
      whether the caller has any :depends-on edge into source-ns whose
      target is NOT in `moved-qns`. Pure miss ⇒ conservative `true`
      (keep the source require) — never drops a require based on KG
      absence alone.
   4. A **pure** planner (`plan-caller-updates`) builds the sequence of
      `ns-edit-file` op maps. Unit-testable with synthetic resolvers.
   5. An **effectful** applier (`update-callers-requires!`) snapshots
     every target file, applies ops sequentially via `ns-edit-file`, and
     rolls every file back if any op errors.

   Why bypass `file-ops/transactional-write!`? The shared dispatch dissocs
   the outer `:op` before calling `ns-edit-file`, which then re-requires
   `:op` for its own sub-operation keyword (`:add-require` /
   `:remove-require` / …) — the two keys collide on a single map. Our
   local rollback keeps the scope minimal.

   Contract (ROP — `hive-dsl.result`)
   ----------------------------------
   Success: {:ok {:callers-updated N
                  :requires-added   [caller-ns ...]
                  :requires-removed [caller-ns ...]
                  :skipped          [{:caller str :reason kw} ...]
                  :preview?         bool
                  :ops-count        N
                  :txn              {:ok true | {:error ...}}}}
   Failure: {:error kw :details map?}"
  (:require [hive-carto.resolve :as lazy]
            [hive-carto.cartography.entry-query :as eq]
            [clojure.string :as str]
            [hive-dsl.result :as result :refer [rescue]]
            [hive-carto.carto-editing.queries :as cq]
            [hive-shape.fs.ops :as file-ops]
            [hive-carto.carto-editing.file-guard :as fg]
            [hive-carto.structural :as structural]
            [hive-carto.cartography.scan.tags :as scan-tags]))

;; =============================================================================
;; Lazy KG bridges (addon boundary)
;; =============================================================================

(def ^:private try-resolve #'lazy/try-resolve)

(defn- query-memory
  "Tag query via the shared :carto slot query. Returns seq of entries or empty.
   Reads 500 by default — a caller sweep is wider than a form lookup."
  [tags project-id & {:keys [limit] :or {limit 500}}]
  (eq/query-entries tags {:project-id project-id
                          :limit      limit
                          :query-fn   (try-resolve eq/facade-sym)}))

(defn- get-entry [id]
  (when-let [f (try-resolve 'hive-carto.cartography.vectordb-facade/get-entry-by-id)]
    (rescue nil
      (f id))))

(defn- batch-get-edges-from [ids]
  (when (seq ids)
    (if-let [f (try-resolve 'hive-carto.artisan.carto.read.edge-helpers/batch-get-edges-from)]
      (rescue {}
        (or (f (vec ids)) {}))
      (when-let [f1 (try-resolve 'hive-mcp.knowledge-graph.edges/get-edges-from)]
        (into {} (map (fn [id] [id (or (f1 id) [])])) ids)))))

;; =============================================================================
;; Pure helpers
;; =============================================================================

(defn- extract-tag
  "Return the value of the first `prefix`-tagged element in `tags`, or nil.

   Re-export of `scan.tags/extract-tag`."
  [prefix tags]
  (scan-tags/extract-tag prefix tags))

(defn- ns-of
  "Namespace portion of a qualified name. `foo.bar/baz` -> `\"foo.bar\"`.
   Returns nil for an unqualified token."
  [qn]
  (when (and qn (string? qn))
    (when-let [i (str/last-index-of qn "/")]
      (subs qn 0 i))))

(defn- derive-alias
  "Default :as value when none is supplied — last dot-segment of the ns.
   `hive-mcp.emacs.daemon-scoring` -> `\"daemon-scoring\"`."
  [target-ns]
  (when (and (string? target-ns) (seq target-ns))
    (last (str/split target-ns #"\."))))

;; =============================================================================
;; Per-caller source-ns exhaustion check
;; =============================================================================

(defn caller-still-uses-source?
  "Does `caller-ns` still depend on forms in `source-ns` that are NOT in
   `moved-qns-set`?

   Returns `true` when the caller still has a live link into an un-moved
   source-ns form (keep the source require), `false` when every caller
   :depends-on edge into source-ns is subsumed by the moved set
   (source require is safe to drop).

   Conservative on KG miss: no entries for caller-ns => return `true`
   (we refuse to drop a require based on zero evidence)."
  [caller-ns source-ns moved-qns-set project-id]
  (let [entries (or (query-memory ["carto" (str "ns:" caller-ns)]
                                  project-id :limit 500)
                    [])
        ids     (into #{} (keep :id) entries)]
    (if (empty? ids)
      true
      (let [edges-map (or (batch-get-edges-from ids) {})
            dep-edges (->> (mapcat val edges-map)
                           (filter #(= :depends-on (:kg-edge/relation %))))
            src-to-qns (->> dep-edges
                            (keep (fn [e]
                                    (when-let [to-entry (get-entry (:kg-edge/to e))]
                                      (extract-tag "qn:" (:tags to-entry)))))
                            (filter #(= source-ns (ns-of %))))]
        (boolean (some #(not (contains? moved-qns-set %)) src-to-qns))))))

;; =============================================================================
;; Pure planner
;; =============================================================================

(defn plan-caller-updates
  "Pure: derive the ns-edit op vector for every caller.

   Inputs (no IO):
     :callers-to-update  set<ns-str>      — from `compute-cut-edges`
     :source-ns          str              — ns being extracted from
     :target-ns          str              — new ns
     :target-alias       str?             — default: `(derive-alias target-ns)`
     :caller-still-uses? fn ns-str -> bool ; true ⇒ keep source require
     :ns->file           fn ns-str -> str? ; nil ⇒ file unresolvable (skip)

   Output:
     {:ops              [{:op-kind :add-require | :remove-require
                          :file str :ns str :as str?} ...]
      :requires-added   [ns-str ...]       ; callers that gained target require
      :requires-removed [ns-str ...]       ; callers that lost source require
      :skipped          [{:caller ns-str :reason kw} ...]
      :alias            str}

   A caller is skipped (never included in ops) when:
     - it equals source-ns or target-ns (a ns never imports itself)
     - `ns->file` returns nil (KG miss + heuristic path miss)"
  [{:keys [callers-to-update source-ns target-ns target-alias
           caller-still-uses? ns->file]}]
  (let [alias   (or target-alias (derive-alias target-ns))
        callers (->> (or callers-to-update #{})
                     (remove #(or (= % source-ns) (= % target-ns)))
                     sort vec)]
    (-> (reduce
         (fn [acc caller-ns]
           (if-let [file (ns->file caller-ns)]
             (let [add-op {:op-kind :add-require
                           :file    file
                           :caller  caller-ns
                           :ns      target-ns
                           :as      alias}
                   still? (boolean (caller-still-uses? caller-ns))
                   rem-op (when-not still?
                            {:op-kind :remove-require
                             :file    file
                             :caller  caller-ns
                             :ns      source-ns})]
               (-> acc
                   (update :ops conj add-op)
                   (update :requires-added conj caller-ns)
                   (cond-> (some? rem-op)
                     (-> (update :ops conj rem-op)
                         (update :requires-removed conj caller-ns)))))
             (update acc :skipped conj
                     {:caller caller-ns :reason :file-not-resolved})))
         {:ops [] :requires-added [] :requires-removed [] :skipped []}
         callers)
        (assoc :alias alias))))

;; =============================================================================
;; Effectful apply with local snapshot/rollback
;; =============================================================================

(defn- backup-files
  "Snapshot contents of a coll of file paths. Returns {file-path str|nil}."
  [files]
  (into {}
        (for [f (distinct files)]
          [f (result/rescue-log "update-callers/backup" nil (slurp f))])))

(defn- restore-files!
  "Restore every file in `touched` from `backups`, but only a file that still
   holds what this run wrote (its post-image in `journal`): a file another
   edit changed since is left as it is. Returns true when every touched file
   was restored."
  [backups touched journal]
  (every? true?
          (for [f touched
                :let [b (get backups f)]
                :when b]
            (result/rescue-log "update-callers/rollback" false
                               (let [entry (find @journal (fg/canonical-path f))]
                                 (if entry
                                   (= :restored (fg/restore-if-unchanged! f b (val entry)))
                                   ;; The write went through a filesystem adapter
                                   ;; the journal does not see (an in-memory
                                   ;; test fs): no post-image to compare, so
                                   ;; restore as before.
                                   (do (fg/guarded-write! f b) true)))))))

(defn- apply-op!
  "Dispatch one plan op to `ns-edit-file`. Preview? toggles disk write."
  [{:keys [op-kind file ns as]} preview?]
  (file-ops/ns-edit-file
   (cond-> {:file file :op op-kind :preview? preview?}
     (some? ns) (assoc :ns ns)
     (some? as) (assoc :as as))))

(defn apply-ops-with-rollback!
  "Effectful: execute a sequence of plan ops with snapshot/restore
   semantics. A preview? run never writes to disk and never needs
   rollback; a real run rolls every touched file back on first error.

   Returns:
     {:ok true :results [op-result ...] :files-touched #{path ...}}
     {:error :op-failed :failed-op op :details op-result
      :rollback-ok? bool :results [op-result ...]}"
  [ops preview?]
  (if (empty? ops)
    {:ok true :results [] :files-touched #{}}
    (let [files   (distinct (map :file ops))
          journal (fg/new-journal)
          run     (fn []
                    (let [backups (when-not preview? (backup-files files))]
                      (loop [remaining ops
                             results   []
                             touched   #{}]
                        (if (empty? remaining)
                          {:ok true :results results :files-touched touched}
                          (let [op     (first remaining)
                                result (apply-op! op preview?)]
                            (if (:error result)
                              (let [rollback-ok? (if preview?
                                                   true
                                                   (restore-files! backups touched journal))]
                                {:error        :op-failed
                                 :failed-op    op
                                 :details      result
                                 :rollback-ok? rollback-ok?
                                 :results      results})
                              (recur (rest remaining)
                                     (conj results result)
                                     (conj touched (:file op)))))))))]
      (if preview?
        (run)
        ;; Every caller file stays locked from snapshot to the last write or
        ;; rollback, and the writes are atomic and journaled, so a concurrent
        ;; carto edit can neither interleave nor be erased by the rollback.
        (try
          (fg/with-file-locks files
            (fg/with-guarded-writes journal (run)))
          (catch clojure.lang.ExceptionInfo e
            (if (fg/conflict-error? e)
              {:error :op-failed :failed-op nil :details {:error (ex-message e)}
               :rollback-ok? true :results []}
              (throw e))))))))

;; =============================================================================
;; Public: composed entry point
;; =============================================================================

(defn update-callers-requires!
  "Propagate an ns extraction to every caller by updating their :require.

   Input:
     {:moved-qns               [qn ...]   ; forms that moved (>=1)
      :source-ns               str        ; original ns
      :target-ns               str        ; new ns
      :target-alias            str|nil    ; default: last dot-segment
      :scope                   str        ; project-id (default: hive-mcp)
      :project-dir             str|nil    ; override for guess-project-dir
      :preview?                bool       ; default false (dry-run flag)
      :remove-source-if-unused? bool}     ; default true

   Output (ROP):
     {:ok {:callers-updated   N
           :requires-added    [caller-ns ...]
           :requires-removed  [caller-ns ...]
           :skipped           [{:caller :reason} ...]
           :preview?          bool
           :alias             str
           :ops-count         N
           :txn               {:ok true | :error :op-failed ...}}}

     {:error :empty-moved-qns}
     {:error :missing-source-ns}
     {:error :missing-target-ns}
     {:error <compute-cut-edges-error> :details map}

   Composition:
     compute-cut-edges ─► plan-caller-updates ─► apply-ops-with-rollback!"
  [{:keys [moved-qns source-ns target-ns target-alias scope
           project-dir preview? remove-source-if-unused?]
    :or   {preview? false remove-source-if-unused? true}}]
  (let [moved-qns (vec (distinct (or moved-qns [])))]
    (cond
      (empty? moved-qns)
      {:error :empty-moved-qns}

      (str/blank? source-ns)
      {:error :missing-source-ns}

      (str/blank? target-ns)
      {:error :missing-target-ns}

      :else
      (let [cut (cq/compute-cut-edges {:qns moved-qns :scope scope})]
        (if-not (contains? cut :ok)
          {:error   (:error cut)
           :details (dissoc cut :error)}
          (let [{:keys [callers-to-update]} (:ok cut)
                moved-set   (set moved-qns)
                proj-dir    (or project-dir (structural/guess-project-dir scope))
                ns->file    (fn [caller-ns]
                              (file-ops/resolve-ns-to-file caller-ns proj-dir))
                still-uses? (if remove-source-if-unused?
                              (fn [caller-ns]
                                (caller-still-uses-source?
                                 caller-ns source-ns moved-set scope))
                              (constantly true))
                plan        (plan-caller-updates
                             {:callers-to-update callers-to-update
                              :source-ns         source-ns
                              :target-ns         target-ns
                              :target-alias      target-alias
                              :caller-still-uses? still-uses?
                              :ns->file          ns->file})
                txn         (apply-ops-with-rollback! (:ops plan) preview?)]
            {:ok {:callers-updated  (count (:requires-added plan))
                  :requires-added   (:requires-added plan)
                  :requires-removed (:requires-removed plan)
                  :skipped          (:skipped plan)
                  :preview?         preview?
                  :alias            (:alias plan)
                  :ops-count        (count (:ops plan))
                  :txn              (select-keys txn
                                                 [:ok :error :failed-op
                                                  :rollback-ok?
                                                  :files-touched])}}))))))
