;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.universe
  "The scope universe applied to rows already stored: the read projection
   that hides the rows a scope holds for files its universe does not grant
   it, and the index hygiene that retracts them.

   The universe is ONE predicate, `discovery/scope-file?`, over the facts ONE
   Boundary collector gathers, `discovery/scope-files`: git's ignore oracle
   (.gitignore and .git/info/exclude) and nested `.git` boundaries. Scan
   discovery, staleness and the read path each project it. Before they did, a
   parent scan walked into nested worktrees and git-ignored trees, and those
   rows outlived the fix: the projections HIDE them, the reap REMOVES them
   (an earlier bug report, CARTO-SCAN-UNIVERSE).

   STRATIFICATION
     Promote   `discovery/foreign-paths` (pure) names the files under the scope
               root its universe rejects. The paths of declared MEMBER projects
               are taken out: their rows leave the parent only by copy
               (`scan/reap-member-files!`), never by this reap.
     Pipeline  `resident-rows` projects a read over the universe: the parent's
               foreign rows drop out, the reading worktree's own rows never do.
     Boundary  `retract-files!` retracts exactly the foreign files' snippet
               rows, the cartography edges incident on them and their hash
               rows, through the injected stores.

   Never-nuke: index rows are derived from source and regenerable, so
   retracting the rows of files OUTSIDE the universe is hygiene, not loss.
   It is still scoped to exactly the files named, never to a whole scope, and
   every call reports what it retracted."
  (:require [hive-dsl.result :as r]
            [hive-spi.log.ports :as log]
            [hive-carto.cartography.members :as members]
            [hive-carto.cartography.reconcile :as reconcile]
            [hive-carto.cartography.reconcile.entries :as reconcile-entries]
            [hive-carto.cartography.reconcile.edges :as reconcile-edges]
            [hive-carto.cartography.scan.adapters :as adapters]
            [hive-carto.cartography.scan.discovery :as discovery]
            [hive-carto.cartography.scan.tags :as tags]
            [hive-carto.cartography.staleness.stat-cache :as stat-cache]
            [hive-carto.cartography.worktree :as wt]
            [hive-carto.cartography.scan.digest :as digest]
            [hive-carto.structural :as structural]
            [clojure.string :as str]
            [hive-carto.cartography.delete-batch :as delete-batch]
            [hive-carto.cartography.scan.cutoff :as scan-cutoff]))

(declare default-owner-of eligible-owner)

(defn declared-qns
  "The qns an outline declares, addressed the way the index writers address
   them (`digest/form->qn` under the outline's `:ns`). nil when `outline` is
   not a parsed outline (missing, `{:error ...}`, no `:ns` or no `:forms`):
   a file that could not be read declares UNKNOWN, never nothing. Pure."
  [outline]
  (when (and (map? outline)
             (not (:error outline))
             (string? (:ns outline))
             (not (str/blank? (:ns outline)))
             (contains? outline :forms))
    (into #{}
          (keep (fn [form]
                  (let [n (some-> (:name form) str)]
                    (when (and n (not (str/blank? n))
                               (not (str/includes? n " "))
                               (not (str/includes? n "^")))
                      (digest/form->qn (:ns outline) form)))))
          (:forms outline))))

(defn reap-plan
  "Promote: what a foreign-file reap may retract without leaving a qn that an
   OWNED file declares without a row. Pure over values:

     `foreign`  the foreign paths to reap;
     `file-ns`  {foreign-path ns}, the namespace each one declares (a path
                with no derivable ns is absent);
     `owners`   {ns {:file owned-path :qns #{qn ...}|nil}}, the owned file of
                the scope that declares each ns and the qns its outline
                declares; `:qns` nil means the outline could not be read.
                An owner may name EVERY dialect file of its ns under `:files`
                (core.clj and core.cljs), with `:qns` the union of their
                outlines; each of them joins `:rescan`.

   Production ids are `(qn, scope)`, so the parent's own form and its copy in
   a nested checkout share ONE row, tagged with whichever file was written
   last. A reap keyed by file would delete the parent's form with it. So:

     - a foreign path whose ns no owned file declares is swept whole
       (`:keep` #{});
     - one whose ns an owned file declares keeps every qn that outline
       declares (`:keep` those qns), and the owned file joins `:rescan`, so
       the same sync re-indexes it and the surviving row is re-tagged;
     - one whose owning outline is UNKNOWN is not reaped at all
       (`:deferred`): what cannot be decided is kept.

   Returns {:keep {path #{qn}} :rescan [owned-path ...] :deferred [path ...]},
   `:rescan` and `:deferred` sorted and distinct."
  [foreign file-ns owners]
  (reduce (fn [plan path]
            (let [nsn   (get file-ns path)
                  owner (when nsn (get owners nsn))]
              (cond
                (nil? owner)
                (assoc-in plan [:keep path] #{})

                (nil? (:qns owner))
                (update plan :deferred (comp vec sort distinct conj) path)

                :else
                (-> plan
                    (assoc-in [:keep path] (set (:qns owner)))
                    (update :rescan (fn [r] (->> (or (seq (:files owner)) [(:file owner)])
                                                 (into r)
                                                 distinct
                                                 sort
                                                 vec)))))))
          {:keep {} :rescan [] :deferred []}
          (distinct (filter string? foreign))))

(defn- entry-tag [prefix entry]
  (tags/extract-tag prefix (:tags entry)))

(defn resident-rows
  "Read projection of the universe: `rows` minus every row of the PARENT
   scope whose file lies under the parent's root (`:root`) yet outside the
   parent's universe -- a row a pre-fix parent scan collected from a nested
   worktree or a git-ignored tree. Such a row answers no read: not the
   parent's, and not a worktree's, which would otherwise get the parent's
   stale copy of its own file next to its fresh one.

   A row the reading WORKTREE owns is never masked, wherever its checkout
   lives: its `:project-id` is the reader's scope id `:pid`, or, for a row
   that carries no `:project-id`, its file lies under the worktree's own
   root `:own-root`. Rows without a file (metadata) and rows outside `:root`
   pass untouched.

   A row whose qn an OWNED file of the parent still declares is never masked
   either: production ids are one per (qn, scope), so the parent's own form
   and its nested copy share one row, tagged with whichever file was written
   last. `:owner-fn` (default `default-owner-of` over the root) answers, per
   ns, the owned file declaring it and its outline's qns; it is consulted
   only for the namespaces of rows the universe would mask. An owner that
   cannot be read (a throw, or `:qns` nil) keeps that ns's rows: what cannot
   be decided is never masked.

   The universe is decided by `:universe-fn` (default `discovery/scope-files`)
   over the candidate files only. A nil `:root` (the scope could not be
   placed) or a collector that fails answers `rows` unmasked: a read degrades
   to the pre-universe answer, never to a hole."
  [rows {:keys [pid parent root own-root universe-fn owner-fn]
         :or   {universe-fn discovery/scope-files}}]
  (if (or (nil? root) (empty? rows))
    rows
    (let [owner-fn  (or owner-fn (fn [nsn] (default-owner-of root nsn)))
          worktree? (and (some? parent) (not= pid parent))
          own?      (fn [entry path]
                      (and worktree?
                           (if-let [owner (:project-id entry)]
                             (= owner pid)
                             (boolean (and own-root (wt/under? own-root path))))))
          file-of   (fn [entry]
                      (let [path (tags/entry-file-path entry)]
                        (when (and path (wt/under? root path) (not (own? entry path)))
                          path)))
          owned     (r/rescue nil (universe-fn root (into #{} (keep file-of) rows)))]
      (if (nil? owned)
        rows
        (let [masked?  (fn [entry] (when-let [p (file-of entry)] (not (contains? owned p))))
              nss      (into #{} (comp (filter masked?) (keep #(entry-tag "ns:" %))) rows)
              ;; per ns: the owning outline's qns, nil for no owned file, or
              ;; ::unknown when the owner could not be read; unknown keeps
              owner    (into {} (map (fn [nsn]
                                       (let [o (r/rescue ::unknown (owner-fn nsn))
                                             fs (when (map? o) (or (seq (:files o)) [(:file o)]))
                                             eligible (when fs (r/rescue nil (universe-fn root (vec fs))))
                                             o (if (and fs (nil? eligible)) ::unknown
                                                   (if fs (eligible-owner o eligible) o))]
                                         [nsn (cond (= ::unknown o)            ::unknown
                                                    (nil? o)                   nil
                                                    (nil? (:qns o))            ::unknown
                                                    :else                      (set (:qns o)))])))
                             nss)
              kept     (fn [entry]
                         (let [q (get owner (entry-tag "ns:" entry))]
                           (if (or (= ::unknown q) (contains? q (entry-tag "qn:" entry)))
                             nil
                             (file-of entry))))]
          (discovery/resident-entries rows owned kept))))))

(def hash-tiers
  "Every tier a file can hold a hash row in: the Clojure tier and the
   polyglot tier. A file outside the universe owes no row in either."
  [tags/perfile-hash-tag tags/polyglot-hash-tag])

(def ^:private nothing-retracted
  {:files 0 :retracted 0 :edges-retracted 0 :hash-rows 0})

(defn- retract-hash-rows!
  "Delete the hash rows, in every tier, whose `file:` is one of `paths`,
   through `store` ({:query (fn [tags]) :delete! (fn [id])}, optionally
   :delete-many! (fn [ids])). Returns {:count N :removed {tier #{file}}}: how
   many rows were deleted, and which files each tier lost. Nothing without a
   store. Every tier's rows are collected first and deleted in one
   `delete-batch/delete-all!` call; any failed delete throws, and the caller
   then cannot name what was removed."
  [{:keys [query delete! delete-many!] :as store} paths]
  (if-not (and query (or delete! delete-many!))
    {:count 0 :removed {}}
    (let [wanted  (set paths)
          victims (reduce (fn [acc tier]
                            (reduce (fn [acc entry]
                                      (let [file (tags/entry-file-path entry)
                                            id   (:id entry)]
                                        (if (and (contains? wanted file)
                                                 (not (contains? (:seen acc) id)))
                                          (-> acc
                                              (update :seen conj id)
                                              (update :ids conj id)
                                              (update-in [:removed tier] (fnil conj #{}) file))
                                          acc)))
                                    acc
                                    (query [tags/carto-tag tier])))
                          {:seen #{} :ids [] :removed {}}
                          hash-tiers)
          {:keys [failed]} (delete-batch/delete-all! store (:ids victims))]
      (when (seq failed)
        (throw (ex-info (str "retract-hash-rows!: " (count failed) " delete(s) failed")
                        {:error :carto/delete-failed :failed failed})))
      {:count (count (:ids victims)) :removed (:removed victims)})))

(defn retract-files!
  "Retract the index rows `project-id` holds for EXACTLY the files named:
   their snippet rows, every cartography edge incident on the ids that sweep
   retracted, and each file's hash rows in every tier. Nothing about any
   other file is touched.

   `files` is either a seq of paths (each swept whole) or a map
   {path #{qn-to-keep ...}}, the `:keep` of `reap-plan`: a row of that file
   whose qn is in its keep set is NOT retracted, and so neither are the edges
   incident on it. That is how a row a nested copy shares with an owned file
   (one production id per qn and scope) survives the reap.

   `deps` is injectable for tests:
     {:sweep-fn (fn [project-id {path keep}] -> {:retracted N :retracted-ids [id ...]})
      :edges-fn (fn [project-id ids]   -> {:retracted N})
      :store    {:query (fn [tags] -> [entry]) :delete! (fn [id] -> _)}}
   `:sweep-fn` defaults to `reconcile/retract-file-snippets!`. `:store`
   defaults to the ISnippetStore method refs `adapters/resolve-store` builds;
   an explicit nil skips the hash rows.

   Brings the staleness layer's stored-hash snapshot up to date: the files
   whose hash rows it deleted are patched out of `project-id`'s snapshot of
   each tier (`stat-cache/remove-stored!`), so the next staleness answer
   reads the rows this call left without reloading the store. When the hash
   sweep failed part way, what it removed cannot be named and every snapshot
   is dropped instead; so are the files' cutoff checkpoints. Best-effort and non-throwing. Returns {:files N
   :retracted N :edges-retracted N :hash-rows N}."
  ([project-id files] (retract-files! project-id files nil))
  ([project-id files deps]
   (let [file->keep (if (map? files)
                      (into {} (filter (comp string? key)) files)
                      (into {} (comp (filter string?) (map (fn [p] [p #{}]))) files))
         paths      (vec (sort (keys file->keep)))]
     (if (empty? paths)
       nothing-retracted
       (let [{:keys [sweep-fn edges-fn]}
             (merge {:sweep-fn reconcile/retract-file-snippets!
                     :edges-fn reconcile-edges/retract-node-edges!}
                    deps)
             store     (if (contains? deps :store)
                         (:store deps)
                         (r/rescue nil (adapters/resolve-store project-id)))
             snippets  (r/rescue-log "carto/universe snippet rows" nil
                         (sweep-fn project-id file->keep))
             ids       (seq (:retracted-ids snippets))
             edges     (when ids
                         (r/rescue-log "carto/universe edges" nil
                           (edges-fn project-id (vec ids))))
             hash-rows (r/rescue-log "carto/universe hash rows" nil
                         (scan-cutoff/forget-files! paths) (retract-hash-rows! store paths))]
         (if hash-rows
           (stat-cache/remove-stored! project-id (:removed hash-rows))
           (stat-cache/invalidate-stored!))
         {:files           (count paths)
          :retracted       (long (or (:retracted snippets) 0))
          :edges-retracted (long (or (:retracted edges) 0))
          :hash-rows       (long (or (:count hash-rows) 0))})))))

(defn- default-ns-of
  "The ns a source path declares by its location, through the reconcile
   bridges' path derivation. nil when it cannot be derived.

   With `project-id`, the ns the retraction itself will use
   (`reconcile-entries/file-ns`: the path, then the `ns:` tag of the rows
   indexed under it), so the reap plan's owner check guards exactly the rows
   `retract-file-snippets!` would delete."
  ([path]
   (when-let [f->ns (:file->ns (reconcile-entries/snippet-bridges))]
     (r/rescue nil (f->ns path))))
  ([project-id path]
   (r/rescue nil (reconcile-entries/file-ns project-id path))))

(def ^:private dialect-exts
  "Every Clojure dialect extension one ns can be declared under."
  [".clj" ".cljs" ".cljc"])

(defn- ns-dialect-files
  "EVERY file of the scope under `root` declaring `nsn` by its location, in
   each dialect (`dialect-exts`) under each source root, plus whatever
   `structural/resolve-ns-to-file` answers. Sorted, distinct, on-disk only."
  [root nsn]
  (let [rel   (-> nsn (str/replace "." "/") (str/replace "-" "_"))
        roots (or (seq (r/rescue nil (structural/discover-source-roots root))) ["src" "test"])
        dir   (fn [sr] (let [f (java.io.File. (str sr))]
                         (if (.isAbsolute f) f (java.io.File. (str root) (str sr)))))
        hit   (r/rescue nil (structural/resolve-ns-to-file nsn root))]
    (->> (concat (when hit [(str hit)])
                 (for [sr roots ext dialect-exts]
                   (.getPath (java.io.File. ^java.io.File (dir sr) (str rel ext)))))
         (filter #(.isFile (java.io.File. ^String %)))
         distinct
         sort
         vec)))

(defn- default-owner-of
  "The scope's own file declaring `nsn` under `root`, with the qns its outline
   declares: {:file path :qns #{qn}|nil}, or nil when the scope has no such
   file.

   EVERY dialect file of the ns counts (a ns may be owned by core.clj AND
   core.cljs): `:files` names them all, `:file` is the first, and `:qns` is
   the union of their outlines' qns, nil when any one of them could not be
   read (what cannot be decided is kept)."
  [root nsn]
  (let [files (ns-dialect-files root nsn)]
    (when (seq files)
      (let [by-file (into {} (map (fn [p] [p (declared-qns
                                              (r/rescue nil (structural/outline {:file p})))])) files)]
        {:file  (first files)
         :files files
         :qns-by-file by-file
         :qns   (when (every? some? (vals by-file))
                  (reduce into #{} (vals by-file)))}))))

(defn- eligible-owner
  "Only eligible dialect files declare protected qns; nil qns defers an
   unreadable eligible outline. A legacy single-file owner has one qn set."
  [owner eligible]
  (when owner
    (let [files (filterv #(contains? eligible %)
                         (or (seq (:files owner)) [(:file owner)]))
          by-file (:qns-by-file owner)
          qns (if by-file
                (let [sets (map #(get by-file %) files)]
                  (when (every? some? sets) (reduce into #{} sets)))
                (when (and (= 1 (count files)) (= (:file owner) (first files)))
                  (:qns owner)))]
      (when (seq files)
        (assoc owner :file (first files) :files files :qns qns)))))

(defn reap-foreign-files!
  "Reap the rows `project-id` holds for files its universe does not grant it.

   `candidates` are paths the caller already holds rows for: the index's own
   file set on a full scan (`scan/indexed-files`), the hash paths staleness
   masked out on a sync (`query/query-stale`'s `:foreign-files`). Each is
   decided again here, so what a caller passes can never widen the reap:

     1. the universe of `project-dir` (`discovery/scope-files`) admits or
        rejects every candidate; one under the root that it rejects is
        foreign (`discovery/foreign-paths`), one outside the root never is;
     2. a foreign path inside a declared MEMBER project is left to
        `scan/reap-member-files!`, whose move is copy-first;
     3. `reap-plan` keeps every qn an OWNED file still declares (production
        ids are one per qn and scope, so a nested copy shares the owned
        form's row), names the owned files to rescan, and defers a path whose
        owning outline cannot be read;
     4. what remains is retracted through `retract-files!`.

   A universe that cannot be decided (the collector failed) reaps nothing.

   `deps` is injectable for tests:
     {:universe-fn (fn [root paths] -> #{owned path ...})
      :members-fn  (fn [root]       -> [MemberRoot ...])
      :ns-fn       (fn [path]       -> ns | nil)
      :owner-fn    (fn [root ns]    -> {:file :qns} | nil)
      :retract-fn  (fn [project-id {path keep}] -> retract-files! summary)}

   Best-effort and non-throwing. Returns {:foreign-files N :retracted N
   :edges-retracted N :hash-rows N :rescan [owned-path ...] :deferred N}:
   the caller MUST rescan `:rescan` in the same sync, so the surviving rows
   are re-indexed from the files that own them."
  ([project-id project-dir candidates]
   (reap-foreign-files! project-id project-dir candidates nil))
  ([project-id project-dir candidates deps]
   (let [{:keys [universe-fn members-fn ns-fn owner-fn retract-fn]}
         (merge {:universe-fn discovery/scope-files
                 :members-fn  members/member-roots
                 ;; the retraction's own derivation (path, then row ns: tag)
                 :ns-fn       (partial default-ns-of project-id)
                 :owner-fn    default-owner-of
                 :retract-fn  retract-files!}
                deps)
         nothing  {:foreign-files 0 :retracted 0 :edges-retracted 0 :hash-rows 0
                   :rescan [] :deferred 0}
         paths    (into [] (comp (filter string?) (distinct)) candidates)
         owned    (when (and (string? project-dir) (seq paths))
                    (r/rescue-log "carto/universe decide" nil
                      (universe-fn project-dir paths)))
         foreign  (if (some? owned)
                    (discovery/foreign-paths project-dir paths owned)
                    [])
         roots    (when (seq foreign)
                    (r/rescue-log "carto/universe members" []
                      (members-fn project-dir)))
         reapable (if (seq roots)
                    (into [] (remove (set (members/resident-paths roots foreign))) foreign)
                    foreign)]
     (if (empty? reapable)
       nothing
       (let [file-ns  (into {} (keep (fn [p] (when-let [n (r/rescue nil (ns-fn p))] [p n])))
                            reapable)
             found    (into {} (keep (fn [n] (when-let [o (r/rescue nil (owner-fn project-dir n))]
                                                 [n o])))
                            (distinct (vals file-ns)))
             ;; an owner the universe itself rejects owns nothing here; of a
             ;; multi-dialect owner only the files the universe grants count
             in-scope (r/rescue-log "carto/universe owners" #{}
                        (universe-fn project-dir
                                     (vec (distinct (mapcat (fn [o] (or (seq (:files o)) [(:file o)]))
                                                            (vals found))))))
             owners   (into {}
                            (keep (fn [[n o]]
                                    (when-let [eligible (eligible-owner o in-scope)]
                                      [n eligible])))
                            found)
             {:keys [keep rescan deferred]} (reap-plan reapable file-ns owners)
             summary  (if (seq keep)
                        (or (r/rescue-log "carto/universe retract" nil
                              (retract-fn project-id keep))
                            {})
                        {})]
         (log/info "carto/reap-foreign-files:" project-id "retracted the rows of"
                   (count keep) "file(s) outside the scope universe;"
                   (count rescan) "owned file(s) to rescan," (count deferred) "deferred")
         {:foreign-files   (count keep)
          :retracted       (long (or (:retracted summary) 0))
          :edges-retracted (long (or (:edges-retracted summary) 0))
          :hash-rows       (long (or (:hash-rows summary) 0))
          :rescan          rescan
          :deferred        (count deferred)})))))

(defn reap-outside-root-files!
  "Retract the rows `project-id` holds for files OUTSIDE its root: paths in
   another checkout (a sibling worktree, an old clone) that a write stamped
   under this scope's key. `foreign-paths` never offers such a path, so
   without this reap the row stayed tracked forever and no watch set rooted
   at the scope could cover it.

   `candidates` are paths the caller already holds rows for (query-stale's
   `:outside-files`). Each is judged again by `discovery/outside-root-paths`
   against `project-dir` and, for a linked worktree, `main-dir` (whose rows
   the worktree inherits), so a caller cannot widen the reap. Owned files are
   never touched, and nothing is rescanned: a file outside the root has no
   owner in this scope.

   `deps` is injectable: {:retract-fn (fn [project-id paths] -> retract-files!
   summary)}. Best-effort and non-throwing. Returns {:outside-files N
   :retracted N :edges-retracted N :hash-rows N}."
  ([project-id project-dir main-dir candidates]
   (reap-outside-root-files! project-id project-dir main-dir candidates nil))
  ([project-id project-dir main-dir candidates deps]
   (let [{:keys [retract-fn]} (merge {:retract-fn retract-files!} deps)
         outside (discovery/outside-root-paths project-dir main-dir candidates)]
     (if (empty? outside)
       {:outside-files 0 :retracted 0 :edges-retracted 0 :hash-rows 0}
       (let [summary (or (r/rescue-log "carto/universe outside-root retract" nil
                           (retract-fn project-id outside))
                         {})]
         (log/info "carto/reap-outside-root-files:" project-id "retracted the rows of"
                   (count outside) "file(s) outside the scope root")
         {:outside-files   (count outside)
          :retracted       (long (or (:retracted summary) 0))
          :edges-retracted (long (or (:edges-retracted summary) 0))
          :hash-rows       (long (or (:hash-rows summary) 0))})))))
