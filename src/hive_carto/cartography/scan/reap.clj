;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.reap
  "The reap family of a full scan: every retraction a scan of a main checkout
   owes the index once its rows no longer match the world.

     vanished  `reap-deleted-files!` (hash-store universe) and
               `reap-orphan-files!` (the index's own universe), behind
               `reap-vanished-files!`;
     worktree  `reap-worktree-files!`, the rows resident in linked worktrees;
     member    `reap-member-files!`, the rows of files that belong to a
               nested member project, moved by copy (`member-migration-plan`);
     foreign   `scan.universe/reap-foreign-files!`, the rows of files under
               the root that the scope universe rejects (git-ignored trees,
               nested checkouts), which hold no hash row and so are invisible
               to every other reap here.

   `reap-stale-files!` runs all of them. Relocated out of `scan` (past the
   size guard); `scan` re-exports every public var at its old FQN."
  (:require [hive-dsl.result :as r]
            [hive-spi.log.ports :as log]
            [hive-carto.cartography.members :as members]
            [hive-carto.cartography.reconcile :as reconcile]
            [hive-carto.cartography.reconcile.edges :as reconcile-edges]
            [hive-carto.cartography.scan.adapters :as adapters]
            [hive-carto.cartography.scan.tags :as tags]
            [hive-carto.cartography.scan.universe :as universe]
            [hive-carto.cartography.worktree :as wt]))

(defn reap-deleted-files!
  "Reap the carto rows of the files a hash pass PROVED gone from disk.

   `hash-summary` is a `store-hashes!` return. ONLY its `:deleted-paths` — the
   files whose on-disk probe answered a definite NO — drive the reap; a file
   this pass merely did not index (narrowed scope, ignored path, heap abort,
   failed probe) never appears there and is never touched.

   Retracts each named file's snippet rows whole (its whole namespace is gone,
   so the scan contributes no keep-qns for it), then every cartography edge
   incident on the retracted ids.

   `deps` is injectable for tests:
     {:sweep-fn (fn [project-id paths] → {:retracted N :retracted-ids [id …]})
      :edges-fn (fn [project-id ids]   → {:retracted N})}

   Best-effort + non-throwing. Returns
   {:deleted-files N :retracted N :edges-retracted N}."
  ([project-id hash-summary]
   (reap-deleted-files! project-id hash-summary
                        {:sweep-fn reconcile/sweep-deleted-files!
                         :edges-fn reconcile-edges/retract-node-edges!}))
  ([project-id hash-summary {:keys [sweep-fn edges-fn]}]
   (let [paths (vec (:deleted-paths hash-summary))]
     (if (empty? paths)
       {:deleted-files 0 :retracted 0 :edges-retracted 0}
       (let [snippets (r/rescue-log "carto/reap deleted-file snippets" nil
                        (sweep-fn project-id paths))
             ids      (seq (:retracted-ids snippets))
             edges    (when ids
                        (r/rescue-log "carto/reap deleted-file edges" nil
                          (edges-fn project-id (vec ids))))]
         {:deleted-files   (count paths)
          :retracted       (long (or (:retracted snippets) 0))
          :edges-retracted (long (or (:retracted edges) 0))})))))

(defn indexed-files
  "The DISTINCT files the carto index holds rows for in `project-id`.

   Reads the index's OWN file set — every `file:` tag on every carto entry in
   the scope — rather than the hash store's. Returns a sorted vector; empty
   when no store resolves."
  [project-id]
  (if-let [store (adapters/resolve-store project-id)]
    (->> (r/rescue [] ((:query store) [tags/carto-tag]))
         (keep tags/entry-file-path)
         distinct
         sort
         vec)
    []))

(defn orphan-files
  "The members of `files` that `exists?` PROVES absent from disk.

   A probe that throws counts as present. Same fail-safe rule the hash pass
   uses: keeping a row that should go costs one stale row, dropping one that
   should stay costs a phantom `:added` forever."
  [files exists?]
  (into [] (filter (fn [fp] (false? (r/rescue true (boolean (exists? fp)))))) files))

(defn reap-orphan-files!
  "Reap the rows of files the INDEX still holds but disk no longer has.

   The universe is the index's own file set (`indexed-files`) probed against
   disk — NOT the hash store's path set, which is what `reap-deleted-files!`
   reads and which does not contain a file indexed without a hash row.

   `deps` is injectable for tests:
     {:list-fn  (fn [project-id]       → [file-path …])
      :exists?  (fn [file-path]        → bool)
      :sweep-fn (fn [project-id paths] → {:retracted N :retracted-ids [id …]})
      :edges-fn (fn [project-id ids]   → {:retracted N})}

   Best-effort + non-throwing. Returns
   {:orphan-files N :retracted N :edges-retracted N}."
  ([project-id] (reap-orphan-files! project-id nil))
  ([project-id deps]
   (let [{:keys [list-fn exists? sweep-fn edges-fn]}
         (merge {:list-fn  indexed-files
                 :exists?  (fn [fp] (.exists (java.io.File. ^String fp)))
                 :sweep-fn reconcile/sweep-deleted-files!
                 :edges-fn reconcile-edges/retract-node-edges!}
                deps)
         paths (orphan-files (r/rescue-log "carto/reap orphan enumerate" []
                               (list-fn project-id))
                             exists?)]
     (if (empty? paths)
       {:orphan-files 0 :retracted 0 :edges-retracted 0}
       (let [snippets (r/rescue-log "carto/reap orphan snippets" nil
                        (sweep-fn project-id paths))
             ids      (seq (:retracted-ids snippets))
             edges    (when ids
                        (r/rescue-log "carto/reap orphan edges" nil
                          (edges-fn project-id (vec ids))))]
         (log/info "carto/reap-orphan-files:" project-id
                   "reaped" (count paths) "files not on disk")
         {:orphan-files    (count paths)
          :retracted       (long (or (:retracted snippets) 0))
          :edges-retracted (long (or (:retracted edges) 0))})))))

(defn reap-vanished-files!
  "Both file-vanished reaps behind one call: the hash-store universe
   (`reap-deleted-files!`) then the index universe (`reap-orphan-files!`).

   Per-universe file counts stay separate; retraction counts are summed.

   Returns {:deleted-files N :orphan-files N :retracted N :edges-retracted N}."
  [project-id hash-summary]
  (let [d (reap-deleted-files! project-id hash-summary)
        o (reap-orphan-files! project-id)]
    {:deleted-files   (long (or (:deleted-files d) 0))
     :orphan-files    (long (or (:orphan-files o) 0))
     :retracted       (+ (long (or (:retracted d) 0)) (long (or (:retracted o) 0)))
     :edges-retracted (+ (long (or (:edges-retracted d) 0))
                         (long (or (:edges-retracted o) 0)))}))

(defn reap-worktree-files!
  "Reap the rows of files that live inside one of this project's LINKED
   WORKTREES. Such a file exists on disk, so neither vanished reap sees it,
   yet under the main checkout's key it shadows the real file with a copy
   from another branch.

   The universe is the index's own file set (`indexed-files`); the worktree
   roots come from `wt/worktree-dirs-of` on `main-dir`. A main-dir that is
   itself a worktree, or has none, yields no roots and no work.

   `deps` is injectable for tests:
     {:list-fn  (fn [project-id]       -> [file-path ...])
      :roots-fn (fn [main-dir]         -> [worktree-dir ...])
      :sweep-fn (fn [project-id paths] -> {:retracted N :retracted-ids [id ...]})
      :edges-fn (fn [project-id ids]   -> {:retracted N})}

   Best-effort + non-throwing. Returns
   {:worktree-files N :retracted N :edges-retracted N}."
  ([project-id main-dir] (reap-worktree-files! project-id main-dir nil))
  ([project-id main-dir deps]
   (let [{:keys [list-fn roots-fn sweep-fn edges-fn]}
         (merge {:list-fn  indexed-files
                 :roots-fn (fn [dir] (mapv :dir (wt/worktree-dirs-of dir)))
                 :sweep-fn reconcile/sweep-deleted-files!
                 :edges-fn reconcile-edges/retract-node-edges!}
                deps)
         roots (r/rescue-log "carto/reap worktree roots" [] (roots-fn main-dir))
         paths (when (seq roots)
                 (wt/worktree-resident-paths
                  roots
                  (r/rescue-log "carto/reap worktree enumerate" []
                    (list-fn project-id))))]
     (if (empty? paths)
       {:worktree-files 0 :retracted 0 :edges-retracted 0}
       (let [snippets (r/rescue-log "carto/reap worktree snippets" nil
                        (sweep-fn project-id paths))
             ids      (seq (:retracted-ids snippets))
             edges    (when ids
                        (r/rescue-log "carto/reap worktree edges" nil
                          (edges-fn project-id (vec ids))))]
         (log/info "carto/reap-worktree-files:" project-id
                   "reaped" (count paths) "files resident in linked worktrees")
         {:worktree-files  (count paths)
          :retracted       (long (or (:retracted snippets) 0))
          :edges-retracted (long (or (:retracted edges) 0))})))))

(defn member-migration-plan
  "Split the `resident` files — rows this scope holds for files that lie in a
   MEMBER project — into what may be deconfigured now and what must wait.
   Pure.

   Migration is by COPY: a row leaves the parent only once the member's own
   scope already holds that file (`member-files-fn` answers the member's
   indexed file set). Until then the parent's row is the ONLY copy, and
   removing it would turn a misattribution into a hole.

   Returns {:reap [path ...] :pending [path ...] :pending-members [pid ...]}."
  [roots resident member-files-fn]
  (let [owner   (fn [p] (some #(when (seq (members/resident-paths [%] [p])) %) roots))
        by-root (group-by owner resident)
        split   (for [[root paths] by-root
                      :when root
                      :let [have (set (member-files-fn (:project-id root)))
                            {copied true missing false} (group-by #(contains? have %) paths)]]
                  {:reap copied :pending missing :pid (:project-id root)})]
    {:reap            (vec (mapcat :reap split))
     :pending         (vec (mapcat :pending split))
     :pending-members (vec (sort (distinct (keep #(when (seq (:pending %)) (:pid %)) split))))}))

(defn reap-member-files!
  "Deconfigure the rows this scope holds for files that belong to a nested
   MEMBER project — one whose own `.hive-project.edn` declares a different
   project-id. Such a file is on disk, so neither vanished reap sees it, yet
   under this scope's key it is a misattribution: it was indexed before the
   member declared itself, or by a scan that did not bound by members
   (an earlier design decision, D1).

   Copy-then-deconfigure (`member-migration-plan`): a file is reaped here only
   when the member's scope already indexes it. The rest are reported under
   `:pending-member-files` / `:pending-members` — scan those members, and the
   next pass of this scope finishes the move.

   `deps` is injectable for tests:
     {:list-fn         (fn [project-id]       -> [file-path ...])
      :roots-fn        (fn [project-dir]      -> [MemberRoot ...])
      :member-files-fn (fn [member-pid]       -> [file-path ...])
      :sweep-fn        (fn [project-id paths] -> {:retracted N :retracted-ids [id ...]})
      :edges-fn        (fn [project-id ids]   -> {:retracted N})}

   Best-effort + non-throwing. Returns
   {:member-files N :pending-member-files N :pending-members [pid ...]
    :retracted N :edges-retracted N}."
  ([project-id project-dir] (reap-member-files! project-id project-dir nil))
  ([project-id project-dir deps]
   (let [{:keys [list-fn roots-fn member-files-fn sweep-fn edges-fn]}
         (merge {:list-fn         indexed-files
                 :roots-fn        members/member-roots
                 :member-files-fn indexed-files
                 :sweep-fn        reconcile/sweep-deleted-files!
                 :edges-fn        reconcile-edges/retract-node-edges!}
                deps)
         roots    (when (string? project-dir)
                    (r/rescue-log "carto/reap member roots" [] (roots-fn project-dir)))
         resident (when (seq roots)
                    (members/resident-paths
                     roots
                     (vec (r/rescue-log "carto/reap member enumerate" []
                            (list-fn project-id)))))
         plan     (if (seq resident)
                    (r/rescue-log "carto/reap member plan"
                      {:reap [] :pending (vec resident) :pending-members []}
                      (member-migration-plan roots resident member-files-fn))
                    {:reap [] :pending [] :pending-members []})
         paths    (:reap plan)
         base     {:member-files         (count paths)
                   :pending-member-files (count (:pending plan))
                   :pending-members      (:pending-members plan)}]
     (when (seq (:pending plan))
       (log/warn "carto/reap-member-files:" project-id "holds"
                 (count (:pending plan)) "file(s) of member project(s)"
                 (:pending-members plan)
                 "not yet indexed under their own scope — scan them to finish the move"))
     (if (empty? paths)
       (assoc base :retracted 0 :edges-retracted 0)
       (let [snippets (r/rescue-log "carto/reap member snippets" nil
                        (sweep-fn project-id paths))
             ids      (seq (:retracted-ids snippets))
             edges    (when ids
                        (r/rescue-log "carto/reap member edges" nil
                          (edges-fn project-id (vec ids))))]
         (log/info "carto/reap-member-files:" project-id
                   "moved" (count paths) "file(s) out to their member scopes")
         (assoc base
                :retracted       (long (or (:retracted snippets) 0))
                :edges-retracted (long (or (:retracted edges) 0))))))))

(defn reap-foreign-rows!
  "The full scan's foreign-row reap: `universe/reap-foreign-files!` over the
   files the index itself holds rows for (`indexed-files`). A foreign row is
   one for a file under `project-dir` that the scope universe rejects (a
   git-ignored tree, a nested checkout). It has no hash row, so no other reap
   names it, and reads only mask it: it stays in the store and skews counts.

   Runs AFTER the vanished, worktree and member reaps, so what it enumerates
   is what they left. A file inside a declared member project is left to
   `reap-member-files!`, and every qn an owned file still declares keeps its
   row (`universe/reap-foreign-files!`). The `:rescan` it names is not acted
   on here: a full scan has just indexed every owned file.

   `deps` is injectable for tests:
     {:list-fn    (fn [project-id] -> [file-path ...])
      :reap-fn    (fn [project-id project-dir candidates] -> reap summary)}

   Best-effort + non-throwing. Returns
   {:foreign-files N :retracted N :edges-retracted N :hash-rows N :deferred N}."
  ([project-id project-dir] (reap-foreign-rows! project-id project-dir nil))
  ([project-id project-dir deps]
   (let [{:keys [list-fn reap-fn]}
         (merge {:list-fn indexed-files
                 :reap-fn universe/reap-foreign-files!}
                deps)
         nothing {:foreign-files 0 :retracted 0 :edges-retracted 0
                  :hash-rows 0 :deferred 0}
         paths   (when (string? project-dir)
                   (r/rescue-log "carto/reap foreign enumerate" []
                     (list-fn project-id)))]
     (if (empty? paths)
       nothing
       (let [res (r/rescue-log "carto/reap foreign" nil
                   (reap-fn project-id project-dir paths))]
         (merge nothing
                (select-keys res [:foreign-files :retracted :edges-retracted
                                  :hash-rows :deferred])))))))

(defn reap-stale-files!
  "Every reap a full scan of a main checkout owes: the two vanished-file
   universes (`reap-vanished-files!`), the rows resident in this project's
   linked worktrees (`reap-worktree-files!`), the rows of files that now
   belong to a nested member project (`reap-member-files!`), and the rows of
   files under the root that the scope universe rejects
   (`reap-foreign-rows!`, run last on what the others left). Per-universe
   file counts stay separate; retraction counts are summed.

   `deps` is injectable for tests; each fn takes the arguments of the reap it
   replaces:
     {:vanished-fn (fn [project-id hash-summary])
      :worktree-fn (fn [project-id project-dir])
      :member-fn   (fn [project-id project-dir])
      :foreign-fn  (fn [project-id project-dir])}

   Returns {:deleted-files N :orphan-files N :worktree-files N
            :member-files N :pending-member-files N :pending-members [pid ...]
            :foreign-files N :retracted N :edges-retracted N}."
  ([project-id project-dir hash-summary]
   (reap-stale-files! project-id project-dir hash-summary nil))
  ([project-id project-dir hash-summary deps]
   (let [{:keys [vanished-fn worktree-fn member-fn foreign-fn]}
         (merge {:vanished-fn reap-vanished-files!
                 :worktree-fn reap-worktree-files!
                 :member-fn   reap-member-files!
                 :foreign-fn  reap-foreign-rows!}
                deps)
         v   (vanished-fn project-id hash-summary)
         w   (worktree-fn project-id project-dir)
         mem (member-fn project-id project-dir)
         f   (foreign-fn project-id project-dir)
         sum (fn [k] (reduce + 0 (map #(long (or (k %) 0)) [v w mem f])))]
     {:deleted-files        (long (or (:deleted-files v) 0))
      :orphan-files         (long (or (:orphan-files v) 0))
      :worktree-files       (long (or (:worktree-files w) 0))
      :member-files         (long (or (:member-files mem) 0))
      :pending-member-files (long (or (:pending-member-files mem) 0))
      :pending-members      (vec (:pending-members mem))
      :foreign-files        (long (or (:foreign-files f) 0))
      :retracted            (sum :retracted)
      :edges-retracted      (sum :edges-retracted)})))
