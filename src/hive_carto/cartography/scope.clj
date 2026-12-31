;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scope
  "Carto scope canonicalization + alias bucketing.

   The :carto KG stores edges under heterogeneous :kg-edge/scope values: a
   bare project-id (\"hive-knowledge\"), an absolute path
   (\"/home/charlie/PP/hive/hive-mcp\"), or an alias. `canonical` resolves an
   input to its project-id; `alias-set` buckets every distinct stored scope
   that resolves to the same project-id so a query can match all of them."
  (:require [clojure.string :as str]
            [hive-dsl.result :as r]
            [hive-carto.cartography.worktree :as wt]
            [hive-carto.runtime.ports :as ports]
            [hive-spi.log.ports :as log]
            [clojure.edn :as edn]
            [hive-carto.cartography.staleness.stat-cache :as stat-cache]
            [hive-carto.cartography.scope-path :as scope-path]
            [malli.core :as m]))

(defn- path-like? [s] (and (string? s) (str/includes? s "/")))

(declare invalidate-on-manifest-change!)

(defonce ^:private seen-manifests
  ;; manifest path -> lastModified, or nil for a manifest seen ABSENT. Absence
  ;; is recorded too: a declaration appearing where a walk once found nothing
  ;; is exactly the change the scope caches must hear about.
  (atom {}))

(defn- observe-manifest!
  "Record `f`'s current state; true when it differs from the last one seen.
   A manifest never observed before is not a change — nothing cached could
   have been derived from it."
  [^java.io.File f]
  (let [k       (.getPath f)
        v       (when (.isFile f) (.lastModified f))
        [old _] (swap-vals! seen-manifests assoc k v)]
    (and (contains? old k) (not= (get old k) v))))

(defn manifest-snapshot
  "Current manifest observations: path -> lastModified (nil = seen absent)."
  []
  @seen-manifests)

(defn- infer-pid-from-path
  "`:project-id` declared by the nearest `.hive-project.edn` at or above
   `path`. nil when no ancestor directory declares one.

   Every manifest the walk passes is OBSERVED: one that appeared, vanished or
   was rewritten since the last walk drops the scope caches
   (`invalidate-on-manifest-change!`). Before this, only a scan completion
   dropped them, so declaring a nested project took effect one scan late and
   that scan was written under the ancestor's scope (an earlier design decision, D1)."
  [path]
  (loop [^java.io.File dir (r/rescue nil (.getAbsoluteFile (java.io.File. ^String path)))
         changed? false]
    (if-not dir
      (do (when changed? (invalidate-on-manifest-change!)) nil)
      (let [f        (java.io.File. dir ".hive-project.edn")
            changed? (or (observe-manifest! f) changed?)
            pid      (when (.exists f)
                       (:project-id
                        (r/rescue nil (edn/read-string (wt/*read-file* f)))))]
        (if pid
          (do (when changed? (invalidate-on-manifest-change!)) pid)
          (recur (.getParentFile dir) changed?))))))

(defn ancestor-project-dir
  "Canonical directory of the nearest `.hive-project.edn` at or above `path`,
   or nil when no ancestor declares a non-blank `:project-id`."
  [path]
  (when (and path (not (str/blank? (str path))))
    (loop [^java.io.File dir
           (r/rescue nil (.getAbsoluteFile (java.io.File. ^String (str path))))]
      (when dir
        (let [manifest (java.io.File. dir ".hive-project.edn")
              pid      (when (.exists manifest)
                         (:project-id
                          (r/rescue nil (edn/read-string (wt/*read-file* manifest)))))]
          (if (and pid (not (str/blank? (str pid))))
            (r/rescue (.getAbsolutePath dir) (.getCanonicalPath dir))
            (recur (.getParentFile dir))))))))

(defn ancestor-dir-for-pid
  "Canonical directory of the nearest `.hive-project.edn` at or above `path`
   whose `:project-id` equals `project-id`.

   Differs from `ancestor-project-dir`, which stops at the FIRST manifest it
   meets: this one keeps walking until the declared id matches, so a file
   inside a child project still resolves the requested ancestor. Returns nil
   when no ancestor declares that id — it never falls back to a near miss."
  [path project-id]
  (when (and path project-id
             (not (str/blank? (str path)))
             (not (str/blank? (str project-id))))
    (let [want (str project-id)]
      (loop [^java.io.File dir
             (r/rescue nil (.getAbsoluteFile (java.io.File. ^String (str path))))]
        (when dir
          (let [manifest (java.io.File. dir ".hive-project.edn")
                pid      (when (.exists manifest)
                           (:project-id
                            (r/rescue nil (edn/read-string (wt/*read-file* manifest)))))]
            (if (= want (str pid))
              (r/rescue (.getAbsolutePath dir) (.getCanonicalPath dir))
              (recur (.getParentFile dir)))))))))

(defn direct-project-id
  "`:project-id` declared by the `.hive-project.edn` in `dir` ITSELF — no
   walk-up. nil when the file is absent, unreadable, declares none, or when
   `dir` is blank."
  [dir]
  (when (and dir (not (str/blank? (str dir))))
    (let [f (java.io.File. ^String (str dir) ".hive-project.edn")]
      (when (.exists f)
        (:project-id (r/rescue nil (edn/read-string (wt/*read-file* f))))))))

(defn ancestor-project-id
  "`:project-id` declared by the nearest `.hive-project.edn` at or above
   `path`. nil when no ancestor directory declares one."
  [path]
  (when (and path (not (str/blank? (str path))))
    (infer-pid-from-path (str path))))

(defn prefer-nearer-declaration
  "Choose between an INFERRED project-id (host registry / index) and the one
   DECLARED by the nearest `.hive-project.edn` at or above `path`.

   The inference stays authoritative except where the declaration is strictly
   nearer to `path`: a member that declares itself inside a workspace the host
   already knows must not be swallowed by that ancestor. Either argument may
   be nil; returns nil only when both are."
  [path inferred declared]
  (cond
    (nil? inferred)       declared
    (nil? declared)       inferred
    (= inferred declared) inferred
    :else
    (let [declared-dir (ancestor-project-dir path)
          inferred-dir (ancestor-dir-for-pid path inferred)]
      (if (and declared-dir inferred-dir
               (str/starts-with? declared-dir (str inferred-dir "/")))
        declared
        inferred))))

(defn- path->pid
  "Project-id for a path: the injected :kg/infer-scope port, unless the
   nearest `.hive-project.edn` declares a project NEARER to the path
   (`prefer-nearer-declaration`). nil when neither answers.

   The one path resolver both `canonical` and the alias bucketing use, so a
   stored path scope is bucketed under the same project a read of that path
   resolves to."
  [path]
  (let [ported (try (ports/invoke-or :kg/infer-scope nil path)
                    (catch Throwable _ nil))
        ported (when (and ported (not= ported "global")) ported)]
    (prefer-nearer-declaration path ported (infer-pid-from-path path))))

(defn canonical
  "Resolve `sc` to a canonical project-id Result. An absolute path is first
   respelled by `scope-path/canonical-scope` (symlinks resolved).

   - path-like input inside a linked git WORKTREE of the project it declares
     -> that worktree's own scope id (`worktree/scope-id`), the identity
     `config/canonical-project-id` writes under for the same path, so a read
     scoped to a worktree path reaches the rows its scan minted
   - path-like input -> the injected :kg/infer-scope port, unless the nearest
     ancestor `.hive-project.edn` declares a project NEARER to the path
   - bare project-id  -> pass through (also resolves known aliases)
   - unresolvable     -> keep (canonical path) verbatim, tagged {:scope/unresolved true}

   ok shape: a project-id string. Never throws across the boundary."
  [sc]
  (cond
    (or (nil? sc) (and (string? sc) (str/blank? sc)))
    (r/err :scope/bad-input {:scope sc})

    (path-like? sc)
    (let [sc (scope-path/canonical-scope sc) inferred (path->pid sc)
          worktree (:scope-id (wt/describe sc {:project-id-fn infer-pid-from-path}))]
      (cond
        worktree (r/ok worktree)
        inferred (r/ok inferred)
        :else    (r/ok (if (instance? clojure.lang.IObj sc)
                         (with-meta sc {:scope/unresolved true})
                         sc))))

    :else
    (r/ok (ports/invoke-or :kg/resolve-project-id sc sc))))

(defprotocol IScopeBucketCache
  "Port for the per-project-id alias-set bucket cache. The read path pulls a
   bucket on miss (bucket-get/bucket-put!); a scan pushes an invalidation
   (bucket-evict! for the scanned project, bucket-invalidate! when the scan
   names none) so the next read re-buckets over the new scope universe."
  (bucket-get [_ pid] "Cached bucket vec for `pid`, or nil on miss.")
  (bucket-put! [_ pid bucket] "Memoize `bucket` for `pid`; returns `bucket`.")
  (bucket-evict! [_ pid] "Drop the cached bucket for `pid`; returns 1 when one was dropped, else 0.")
  (bucket-invalidate! [_] "Drop every cached bucket; returns the count dropped."))

(def ^:private alias-cache (atom {}))

(defn- live-scopes
  "Distinct :kg-edge/scope values present in the :carto slot."
  []
  (->> (ports/invoke-or :kg/query []
                        :carto '[:find ?s :where [?e :kg-edge/scope ?s]])
       (map first)
       distinct
       vec))

(defn- resolves-to?
  "True if stored scope `s` resolves to canonical project-id `pid` (by alias
   resolution or by path-inference)."
  [s pid]
  (or (= s pid)
      (= (ports/invoke-or :kg/resolve-project-id s s) pid)
      (and (path-like? s)
           (= pid (path->pid s)))))

(defrecord AtomBucketCache [state]
  IScopeBucketCache
  (bucket-get [_ pid] (get @state pid))
  (bucket-put! [_ pid bucket] (swap! state assoc pid bucket) bucket)
  (bucket-evict! [_ pid]
    (let [[old _] (swap-vals! state dissoc pid)]
      (if (contains? old pid) 1 0)))
  (bucket-invalidate! [_]
    (let [[old _] (reset-vals! state {})]
      (count old))))

(def ^:private bucket-cache
  "Composition root: the read-path alias bucket cache, an AtomBucketCache over
   the `alias-cache` atom."
  (->AtomBucketCache alias-cache))

(defonce ^:private bucket-generations
  ;; {:epoch n :pids {pid n}}: bumped by every invalidation, read by a refill
  ;; before and after it stores, so a bucket computed across a scan is dropped.
  (atom {:epoch 0 :pids {}}))

(defn- bucket-stamp [pid]
  (let [m @bucket-generations]
    [(:epoch m) (get-in m [:pids pid] 0)]))

(defn- compute-bucket [pid]
  (let [scopes (try (live-scopes) (catch Throwable _ []))]
    (->> scopes (filter #(resolves-to? % pid)) (into #{pid}) vec)))

(defn- refill-bucket!
  "Compute and cache `pid`'s bucket. The bucket is evicted again when an
   invalidation for `pid` landed while it was being computed."
  [pid]
  (let [stamp  (bucket-stamp pid)
        bucket (compute-bucket pid)]
    (bucket-put! bucket-cache pid bucket)
    (when (not= stamp (bucket-stamp pid))
      (bucket-evict! bucket-cache pid))
    bucket))

(defn alias-set
  "All distinct stored :kg-edge/scope values resolving to canonical `pid`,
   for use as a [?scope ...] collection input. Cached per pid via the
   IScopeBucketCache port; a miss is refilled once for all concurrent callers
   of the same pid (single-flight). Always includes `pid` itself so an
   unindexed/path scope still matches."
  [pid]
  (or (bucket-get bucket-cache pid)
      (try
        (stat-cache/single-flight [::alias-set pid] #(refill-bucket! pid))
        (catch clojure.lang.ExceptionInfo _
          (compute-bucket pid)))))

(defn clear-alias-cache!
  "Drop the alias bucket cache (test/maintenance). Returns the count dropped."
  []
  (swap! bucket-generations update :epoch inc)
  (bucket-invalidate! bucket-cache))

(defonce ^:private project-dir-cache
  ;; project-id -> directory string, or `dir-cache-miss` for a proven miss
  (atom {}))

(def ^:private dir-cache-miss ::no-project-dir)

(defn cached-project-dir
  "Memoized project-id -> on-disk directory, computed by `resolve-fn` on a miss.

   Caches the MISS as well as the hit: a project the index cannot place is
   proven unplaceable until the index changes, so re-deriving it per call buys
   nothing. Both are dropped by `invalidate-on-scan!` — a scan is the only
   event that can change the answer. Returns the directory, or nil."
  [project-id resolve-fn]
  (when project-id
    (let [cached (get @project-dir-cache project-id ::absent)
          value  (if (= ::absent cached)
                   (let [v (or (resolve-fn) dir-cache-miss)]
                     (swap! project-dir-cache assoc project-id v)
                     v)
                   cached)]
      (when-not (= dir-cache-miss value) value))))

(defn clear-project-dir-cache!
  "Drop the derived project-dir cache. Returns the number of entries dropped."
  []
  (let [n (count @project-dir-cache)]
    (reset! project-dir-cache {})
    n))

(defn project-dir-cache-snapshot
  "Current derived project-dir cache: project-id -> directory or ::no-project-dir."
  []
  @project-dir-cache)

(declare canonical-pid)

(defn invalidate-on-scan!
  "Scan-completion hook: drop the cached alias bucket and derived project-dir
   entry of the scanned `project-id` (its canonical id and, for a worktree, its
   parent), so the next read of that project re-buckets over the post-scan
   :kg-edge/scope universe and a newly indexed project places itself. Other
   projects' buckets stay warm. With no project-id (or a blank one) every
   bucket and the whole project-dir cache are dropped. Returns the number of
   cached alias buckets dropped."
  ([]
   (let [dropped (clear-alias-cache!)]
     (clear-project-dir-cache!)
     dropped))
  ([project-id]
   (if (or (nil? project-id) (str/blank? (str project-id)))
     (invalidate-on-scan!)
     (let [pid  (str project-id)
           cpid (canonical-pid pid)
           pids (distinct (remove nil? [pid cpid (wt/parent-of cpid)]))]
       (swap! bucket-generations update :pids
              (fn [m] (reduce #(update %1 %2 (fnil inc 0)) m pids)))
       (swap! project-dir-cache #(apply dissoc % pids))
       (reduce + (map #(bucket-evict! bucket-cache %) pids))))))

(defonce ^:private manifest-listeners
  ;; key -> (fn [] ...), called after the scope caches drop on a manifest
  ;; change. The seam other caches (the host project tree, a staleness
  ;; snapshot) join without this namespace knowing them.
  (atom {}))

(defn add-manifest-listener!
  "Register `f` (no args) under `k`, to run whenever a `.hive-project.edn`
   change drops the scope caches. Re-registering `k` replaces it."
  [k f]
  (swap! manifest-listeners assoc k f)
  k)

(defn remove-manifest-listener!
  "Drop the listener registered under `k`."
  [k]
  (swap! manifest-listeners dissoc k)
  k)

(defn invalidate-on-manifest-change!
  "A `.hive-project.edn` appeared, vanished or changed: every derived scope
   answer may now be wrong, since a declaration moves the boundary between
   scopes rather than touching one of them. Drops every alias bucket and the
   whole project-dir cache, then runs the manifest listeners (each isolated).
   Returns the number of alias buckets dropped."
  []
  (let [dropped (invalidate-on-scan!)]
    (log/info "carto/scope: .hive-project.edn changed — scope caches dropped"
              {:alias-buckets dropped})
    (doseq [[k f] @manifest-listeners]
      (r/rescue-log (str "carto/scope manifest listener " k) nil (f)))
    dropped))

(defn canonical-pid
  "Raw scope (project-id | absolute path | alias | nil) -> canonical
   project-id. Unresolvable / nil / blank input is returned unchanged so
   downstream cross-project fallback still applies."
  [sc]
  (if (or (nil? sc) (and (string? sc) (str/blank? sc)))
    sc
    (let [c (canonical sc)]
      (if (r/ok? c) (:ok c) sc))))

(defn resolve-scope
  "Raw scope -> {:pid <canonical project-id or nil> :scopes <alias-set bucket
   vec or nil>}. nil/blank scope -> {:pid nil :scopes nil} (no filter /
   cross-project).

   THE single source of read-path scope canonicalization: the SlotRepository
   and every carto read handler (carto_callers/callees/definition/search,
   batch-call-edges-by-qn, semantic-grep, cut-edges, detectors) bucket scope
   through this so a path-form scope and the project-id form match the same
   heterogeneously-tagged edges/snippets. See an earlier bug report.

   A WORKTREE scope (`<pid>@<branch>`, or a path inside one) INHERITS its
   parent: the bucket is the worktree's own id FIRST, then the parent's whole
   alias bucket. `entry-query/query-entries` fans out over the bucket in
   order and dedupes, so a declaration the worktree re-indexed answers from
   its own row and every other declaration answers from the parent's. This
   is the read half of indexing a worktree as a delta rather than as a
   second project."
  [sc]
  (if (or (nil? sc) (and (string? sc) (str/blank? sc)))
    {:pid nil :scopes nil}
    (let [pid    (canonical-pid sc)
          parent (wt/parent-of pid)]
      (if (= parent pid)
        {:pid pid :scopes (alias-set pid)}
        {:pid    pid
         :parent parent
         :scopes (vec (distinct (concat [pid] (alias-set parent))))}))))

;; =============================================================================
;; Contracts. Scopes and paths pool bare ids, absolute paths (existing and
;; absent), worktree scope ids and blanks, so canonicalization reaches its
;; bad-input / path / bare-id branches.
;; =============================================================================

(def RawScope
  "A scope as callers send it."
  [:maybe [:string {:gen/elements ["hive-carto" "" "  " "/tmp" "/tmp/carto-no-such-scope"
                                   "hive-carto@topic" "hive-mcp"]}]])

(def PathLike
  "A path (or blank / nil) to walk up from."
  [:maybe [:string {:gen/elements ["/tmp" "/tmp/carto-no-such-scope/a/b.clj" "" "src/a.clj"]}]])

(def ProjectId [:maybe :string])

(def ResolvedScope
  "`resolve-scope` answer."
  [:map [:pid [:maybe :string]] [:scopes [:maybe [:vector :string]]]
   [:parent {:optional true} :string]])

(m/=> manifest-snapshot [:=> [:cat] [:map-of :string [:maybe :int]]])
(m/=> ancestor-project-dir [:=> [:cat PathLike] [:maybe :string]])
(m/=> ancestor-dir-for-pid [:=> [:cat PathLike ProjectId] [:maybe :string]])
(m/=> direct-project-id [:=> [:cat PathLike] :any])
(m/=> ancestor-project-id [:=> [:cat PathLike] :any])
(m/=> prefer-nearer-declaration [:=> [:cat PathLike ProjectId ProjectId] ProjectId])
(m/=> canonical [:=> [:cat RawScope] [:or [:map [:ok :string]] [:map [:error :keyword]]]])
(m/=> alias-set [:=> [:cat :string] [:vector :string]])
(m/=> clear-alias-cache! [:=> [:cat] [:int {:min 0}]])
(m/=> cached-project-dir [:=> [:cat ProjectId ifn?] [:maybe :string]])
(m/=> clear-project-dir-cache! [:=> [:cat] [:int {:min 0}]])
(m/=> project-dir-cache-snapshot [:=> [:cat] map?])
(m/=> invalidate-on-scan! [:function [:=> [:cat] [:int {:min 0}]] [:=> [:cat RawScope] [:int {:min 0}]]])
(m/=> add-manifest-listener! [:=> [:cat :any ifn?] :any])
(m/=> remove-manifest-listener! [:=> [:cat :any] :any])
(m/=> invalidate-on-manifest-change! [:=> [:cat] [:int {:min 0}]])
(m/=> canonical-pid [:=> [:cat RawScope] RawScope])
(m/=> resolve-scope [:=> [:cat RawScope] ResolvedScope])
