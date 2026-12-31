;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.hashes
  "L3 per-file content-hash persistence pipeline (stratified design).

   `store-hashes!*` is the pure-ish testable core: every effect is injected via
   the store map {:query :add! :delete! (+ optional :emit!)} — no
   requiring-resolve, no state, no backend knowledge. The concrete store + emit
   sink are wired by the composition root: `scan.adapters/resolve-store` projects
   a `VectordbSnippetStore` (ISnippetStore) + async `HiveEventSink` (IEventSink)
   into this {:query :add! :delete! :emit!} shape via named method-refs (step 13).

   CPPB: the store's :query Collects existing hash rows -> the reduce Promotes
   each file to a hash snippet -> :add!/:delete! Persist the upsert -> :emit!
   Broadcasts a best-effort :carto/hash-updated event per changed file."
  (:require [hive-carto.cartography.scan.digest :as digest]
            [hive-carto.cartography.scan.tags :as tags]
            [clojure.set :as set]
            [hive-dsl.result :as r]
            [hive-carto.cartography.delete-batch :as delete-batch]))

(defn store-hashes!*
  "Per-file hash upsert — pure-ish core, parameterised on the store.

   store         — {:query   (fn [tags]   → seq-of-entries conjunctive on tags)
                    :add!    (fn [entry]  → entry-id)
                    :delete! (fn [id]     → _)
                    :delete-many! (fn [ids] → {:deleted-ids :failed}) OPTIONAL —
                              every delete of the pass in ONE call; absent ⇒
                              one :delete! per id.
                    :emit!   (fn [fp sha] → _)   OPTIONAL — best-effort event
                              sink; nil / absent ⇒ no-op (used by tests).
                    :exists? (fn [fp]     → bool) OPTIONAL — on-disk probe used
                              to tell a REMOVED file from one this pass merely
                              did not index; defaults to a java.io.File check.}
   file-hashes   — {file-path → sha256-hex}
   project-id    — scope for the entries.
   opts          — OPTIONAL tier selector. One pipeline serves every engine;
                   only the namespace it writes into changes.
                     :hash-tag        entry tag  (default `perfile-hash-tag`,
                                      the Clojure tier)
                     :id-prefix       canonical-id prefix, so two tiers that
                                      both index one file do not collide on
                                      the same point-id
                     :migrate-legacy? sweep the pre-tier aggregate-hashes
                                      blob (default true; false for tiers that
                                      never had a legacy layout)
                     :disowned?       (fn [fp] -> bool) OPTIONAL — a path this
                                      scope no longer owns though it is still
                                      on disk (it lies in a nested MEMBER
                                      project). Its row is dropped instead of
                                      carried forward, and reported under
                                      `:disowned-paths`, NEVER `:deleted-paths`:
                                      the file is not gone, so nothing may reap
                                      its forms on this evidence.

   Behaviour:
     - One snippet per file tagged
       [\"carto\" \"hash\" \"file:<path>\" \"sha:<hex>\"],
       :content = sha256-hex (kept for back-compat with the legacy reader).
     - Existing entry + same hash → noop.
     - Existing entry + different hash → delete-then-insert at the SAME
       canonical id (path-keyed) — qdrant point-id is identical, so the
       row is overwritten in place rather than orphaning the previous one.
     - New path → insert at canonical id.
     - Path present in store but absent from file-hashes → SPLIT on `exists?`:
         * file gone from disk  → delete (real removal), and the path is
           reported in `:deleted-paths`
         * file still on disk   → PRESERVE the row untouched (carried forward)
     - Legacy [\"carto\" \"hashes\"] blob entries → delete (migration).
     - Emits :carto/hash-updated per added/updated file (best-effort, via :emit!).

   Every delete of the pass (replaced, removed, disowned and legacy rows) is
   collected first and issued once, through `delete-batch/delete-all!`, BEFORE
   any add: an updated row's add lands on the id its old row was deleted from,
   so the add must follow. A delete that fails throws :carto/delete-failed
   before anything is added, as the per-row delete it replaces threw.

   The preserve branch is what keeps a full `scan-project!` from undoing what
   `carto sync` healed. scan's file set comes from clojure-lsp var-defs; the
   staleness walk's comes from the filesystem, and the two never fully agree —
   a def-less .clj, a fixture outside the analysed classpath, an .edn scan does
   not index. Before this split, every full scan deleted those rows, so
   `query-stale` reported them `:added` forever, `baseline/classify` could never
   answer `:warm-fresh`, and both `carto auto`'s no-op path and the scan delta
   gate were unreachable. Preserving a still-present file's row also keeps the
   NEXT change to it detectable as `:modified` rather than perpetual `:added`.
   Mirrors codebase-memory-mcp's `find_deleted_files`, which carries
   \"mode-skipped\" hash rows forward and deletes only on a real stat miss.

   Identity for hash-tracking entries is `(file-path, project-id)`,
   computed via `generate-entry-id` over a synthetic qn `::file-hash::<fp>`.
   Same path always lands on the same qdrant point-id, regardless of
   sha churn.

   The sha is also encoded as a `sha:<hex>` tag because the qdrant carto
   backend's query projection excludes `:content` from results, so
   reading the hash off `:content` returns nil. Same-hash dedupe checks
   the tag (via `entry-sha`) instead of `:content`.

   Returns a summary map:
     {:added N :updated N :deleted N :preserved N :migrated? bool
      :deleted-paths #{file-path …}}.

   `:deleted-paths` names EXACTLY the files whose `exists?` probe answered a
   definite NO — never a file this pass merely did not index, and never one
   whose probe threw. It is the sanctioned input to a downstream whole-file
   reap (snippet rows + the edges incident on them)."
  ([store file-hashes project-id]
   (store-hashes!* store file-hashes project-id nil))
  ([{:keys [query add! emit! exists?] :as store} file-hashes project-id
    {:keys [hash-tag id-prefix migrate-legacy? disowned?]
     :or   {hash-tag        tags/perfile-hash-tag
            id-prefix       "::file-hash::"
            migrate-legacy? true}}]
  (let [hash-id          (fn [fp] (digest/generate-entry-id (str id-prefix fp) project-id))
        emit!            (or emit! (fn [_ _] nil))
        exists?          (or exists? (fn [fp] (.exists (java.io.File. ^String fp))))
        perfile-existing (or (query [tags/carto-tag hash-tag]) [])
        legacy-existing  (if migrate-legacy?
                           (or (query [tags/carto-tag tags/legacy-hashes-tag]) [])
                           [])
        path->entry      (tags/build-path->entry perfile-existing)
        desired          (set (keys file-hashes))
        existing-paths   (set (keys path->entry))
        absent           (set/difference existing-paths desired)
        ;; Fail-safe: only a file that is demonstrably gone is reaped. Any
        ;; probe error counts as "still there" — losing a row costs a phantom
        ;; :added forever, keeping one costs a single stale sha.
        gone?            (fn [fp] (false? (r/rescue true (boolean (exists? fp)))))
        to-remove        (into #{} (filter gone?) absent)
        ;; A present file in a member project: this scope stops tracking it.
        ;; A throwing predicate keeps the row, same fail-safe as `gone?`.
        to-disown        (if disowned?
                           (into #{}
                                 (filter #(true? (r/rescue false (boolean (disowned? %)))))
                                 (set/difference absent to-remove))
                           #{})
        preserved        (- (count absent) (count to-remove) (count to-disown))
        ;; Plan: which files are (re)written, and as :added or :updated.
        writes           (into []
                               (keep (fn [[fp sha]]
                                       (let [existing (get path->entry fp)]
                                         (cond
                                           (= sha (tags/entry-sha existing)) nil
                                           (some? existing) [fp sha :updated (:id existing)]
                                           :else            [fp sha :added nil]))))
                               file-hashes)
        delete-ids       (-> []
                             (into (keep #(nth % 3)) writes)
                             (into (keep #(:id (get path->entry %))) to-remove)
                             (into (keep #(:id (get path->entry %))) to-disown)
                             (into (keep :id) legacy-existing))
        {:keys [failed]} (delete-batch/delete-all! store delete-ids)
        _                (when (seq failed)
                           (throw (ex-info (str "store-hashes!*: " (count failed)
                                                " hash-row delete(s) failed")
                                           {:error  :carto/delete-failed
                                            :failed failed})))
        upsert-summary
        (reduce
          (fn [acc [fp sha kind _]]
            (add! {:id         (hash-id fp)
                   :type       "snippet"
                   :content    sha
                   :tags       [tags/carto-tag hash-tag
                                (tags/file-path-tag fp)
                                (tags/sha-tag sha)]
                   :duration   "long"
                   :project-id project-id})
            (emit! fp sha)
            (update acc kind inc))
          {:added 0 :updated 0 :deleted 0 :preserved preserved :migrated? false}
          writes)
        summary (cond-> (-> upsert-summary
                            (update :deleted + (count to-remove))
                            (assoc :deleted-paths to-remove))
                  (seq to-disown)       (assoc :disowned (count to-disown)
                                               :disowned-paths to-disown)
                  (seq legacy-existing) (assoc :migrated? true))]
    summary)))

(defn hash-write-delta
  "What a `store-hashes!*` call changed in its tier, as
   {:upserts {file sha} :removed #{file}}, or nil when that is unknown: the
   call threw (`summary` nil), or it migrated a legacy blob whose rows the
   delta cannot name. Every file of `file-hashes` holds its sha after a
   successful call, whether its row was written or already equal. Pure."
  [file-hashes summary]
  (when (and (map? summary) (not (:migrated? summary)))
    {:upserts file-hashes
     :removed (into (set (:deleted-paths summary)) (:disowned-paths summary))}))

(defn file-content-hash
  "Compute SHA-256 hash of a file's content. Returns hex string or nil."
  [file-path]
  (r/rescue nil (digest/sha256 (slurp file-path))))
