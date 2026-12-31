;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.staleness.stat-cache
  "The three things that make a staleness answer cheap enough to attach to
   every read, without making it less true.

   The hashing probe used to cost a full scope sweep per query: read every
   stored hash row from the vector store, then slurp and SHA-256 every
   tracked file. With hundreds of agents reading at once, that sweep ran
   concurrently per call on the same scope. Each lever here removes one part
   of it:

     `stat-hash`      skips the content hash when a file's (mtime, size) is
                      unchanged since it was last hashed, the way git's index
                      does. A file modified too close to its last hash is
                      rehashed anyway (the racy window), so a same-size edit
                      inside the timestamp granularity is never missed.

     `stored-hashes`  holds the stored {file sha} map per scope and tier. A
                      hash write patches it in place (`patch-stored!`), so
                      only a scope's first read scrolls the store; a writer
                      that cannot name its effect drops it
                      (`invalidate-stored!`). `stored-ttl-ms` bounds a
                      writer that does neither.

     `single-flight`  lets concurrent callers asking the same question share
                      one computation instead of each running their own.

   A leaf namespace on purpose: the scan pipeline invalidates through it, so
   it must not require the query layer that requires scan."
  (:require [hive-carto.cartography.scan.hashes :as hashes]
            [hive-carto.cartography.scan.tags :as tags]
            [clojure.string :as str]))

(declare single-flight)

;; =============================================================================
;; Stat-filtered content hashes
;; =============================================================================

(def racy-window-ms
  "A cached hash is trusted only when the file's mtime was at least this far
   in the past when the hash was taken. Inside the window a later write could
   leave (mtime, size) unchanged on a coarse-timestamp filesystem, so the file
   is hashed again rather than assumed."
  2000)

(def max-stat-entries
  "Entry cap for the stat cache. Crossing it clears the cache, which costs one
   round of rehashing and never a wrong answer."
  200000)

(defonce ^:private stats (atom {}))

(defn- trusted-sha
  "The cached sha for `entry` when it still describes a file with this `mtime`
   and `size`, and was taken outside the racy window. Else nil. Pure."
  [entry mtime size]
  (let [{cached-mtime :mtime cached-size :size :keys [sha at]} entry]
    (when (and sha
               (= cached-mtime mtime)
               (= cached-size size)
               (> (- (long at) (long mtime)) (long racy-window-ms)))
      sha)))

(defn stat-hash
  "SHA-256 hex of `path`'s content, or nil when it cannot be read. Answers
   from the cache when the file's (mtime, size) is unchanged since it was
   hashed outside the racy window; otherwise hashes with `hash-fn` (default
   `scan.hashes/file-content-hash`, the function scans store hashes with, so
   the two always agree) and records the result."
  ([path] (stat-hash hashes/file-content-hash path))
  ([hash-fn path]
   (let [f     (java.io.File. ^String path)
         mtime (.lastModified f)]
     (if (zero? mtime)
       ;; Missing, or unreadable metadata: never trust the cache for it.
       (do (swap! stats dissoc path)
           (hash-fn path))
       (let [size (.length f)]
         (or (trusted-sha (get @stats path) mtime size)
             (let [now (System/currentTimeMillis)
                   sha (hash-fn path)]
               (if sha
                 (swap! stats (fn [m]
                                (assoc (if (>= (count m) max-stat-entries) {} m)
                                       path {:mtime mtime :size size :sha sha :at now})))
                 (swap! stats dissoc path))
               sha)))))))

(defn clear-stats!
  "Forget every cached file hash. Returns nil."
  []
  (reset! stats {})
  nil)

;; =============================================================================
;; Stored-hash snapshot
;; =============================================================================

(def stored-ttl-ms
  "Age past which a stored-hash snapshot is reloaded. Every hash writer
   patches it (`patch-stored!`) or drops it (`invalidate-stored!`), so the
   age only bounds a writer that does neither. An expired snapshot still
   answers while ONE background reload replaces it."
  60000)

(defonce ^:private stored (atom {}))

(defonce ^:private writes (atom 0))

(defn- tier-of [hash-tag] (or hash-tag tags/perfile-hash-tag))

(defn- snapshot-key
  "[scope tier loader]. `:cache-scope`, when given, is the canonical scope
   the writers name, so a reader that spells its scope as a path is patched
   by the same writes."
  [loader {:keys [scope hash-tag cache-scope]}]
  [(or cache-scope scope) (tier-of hash-tag) loader])

(defn- load-snapshot!
  "Run `loader` and cache its answer under `k`, unless a hash write landed
   while it ran: that answer may predate the write, so it is returned but
   not kept."
  [loader opts k]
  (let [gen   @writes
        now   (System/currentTimeMillis)
        value (loader opts)]
    (when (= gen @writes)
      (swap! stored assoc k {:at now :value value}))
    value))

(defn stored-hashes
  "The stored {file sha} map `loader` returns for `opts`, from the snapshot
   when one is held.

   Only a scope's first read waits on `loader`. Hash writes patch the
   snapshot in place (`patch-stored!`). A snapshot older than
   `stored-ttl-ms` still answers, and one background reload replaces it.

   The loader itself is part of the cache key, so a caller that substitutes
   a different loader (a test stub, another tier's reader) never reads a
   snapshot some other loader produced."
  [loader opts]
  (let [k (snapshot-key loader opts)
        {:keys [at value] :as held} (get @stored k)]
    (cond
      (nil? held)
      (single-flight [::stored k] #(load-snapshot! loader opts k))

      (>= (- (System/currentTimeMillis) (long at)) (long stored-ttl-ms))
      (do (future
            (try (single-flight [::stored k] #(load-snapshot! loader opts k))
                 (catch Throwable _ nil)))
          value)

      :else value)))

(defn invalidate-stored!
  "Drop every stored-hash snapshot, for a writer that cannot name what it
   changed. The next staleness answer reads the store again. Returns nil."
  []
  (swap! writes inc)
  (reset! stored {})
  nil)

(defn- family?
  "True when snapshot scope `s` reads rows written under `scope`: the scope
   itself, or a worktree of it (`<scope>@<branch>`), which inherits its rows.
   Pure."
  [s scope]
  (and (string? s) (string? scope)
       (or (= s scope) (str/starts-with? s (str scope "@")))))

(defn patch-snapshot
  "`value`, a stored {file sha} map, after a hash write's `delta`
   {:upserts {file sha} :removed #{file}}. Pure."
  [value {:keys [upserts removed]}]
  (apply dissoc (merge value upserts) removed))

(defn patch-snapshots
  "The snapshot map `m` after a hash write to `scope`'s tier `hash-tag`.
   The snapshot of exactly that scope and tier is patched with `delta` and
   keeps its age. A worktree of `scope` reads the written rows through its
   own inheritance, so its snapshots are dropped. A nil `delta` drops every
   snapshot of the scope family. Other scopes and tiers are kept. Pure."
  [m scope hash-tag delta]
  (let [tier (tier-of hash-tag)]
    (reduce-kv
     (fn [acc [s t :as k] v]
       (cond
         (not (family? s scope))           (assoc acc k v)
         (and delta (= s scope) (= t tier)) (assoc acc k (update v :value patch-snapshot delta))
         (and delta (= s scope))           (assoc acc k v)
         :else                             acc))
     {} m)))

(defn patch-stored!
  "Apply a hash write to the snapshots it changed (`patch-snapshots`)
   instead of dropping them all, so the next read does not scroll the
   store. A load in flight during the write is not kept. Returns nil."
  [scope hash-tag delta]
  (swap! writes inc)
  (swap! stored patch-snapshots scope hash-tag delta)
  nil)

(def hash-tiers
  "The tag of every tier a hash row can live in."
  #{tags/perfile-hash-tag tags/polyglot-hash-tag})

(defn hash-removals
  "{tier #{file}}: the hash rows among `entries` whose :id is in
   `deleted-ids`, grouped by the tier tag they carry. Entries that are not
   hash rows (no tier tag or no `file:` tag) are ignored. Pure."
  [entries deleted-ids]
  (let [deleted (set deleted-ids)]
    (reduce (fn [acc e]
              (let [tier (some #(when (contains? hash-tiers %) %) (:tags e))
                    file (tags/entry-file-path e)]
                (if (and tier file (contains? deleted (:id e)))
                  (update acc tier (fnil conj #{}) file)
                  acc)))
            {}
            entries)))

(defn remove-stored!
  "Patch `scope`'s snapshots after its hash rows for `tier->files`
   ({tier #{file}}) were deleted, as a {:upserts {} :removed #{file}} delta
   per tier (`patch-stored!`). Returns nil."
  [scope tier->files]
  (doseq [[tier files] tier->files
          :when (seq files)]
    (patch-stored! scope tier {:upserts {} :removed (set files)}))
  nil)

(defn note-deleted!
  "Bring the snapshots up to date after a bulk delete of `scope`'s rows.

   `entries` are the rows the caller asked to delete (each with :id and
   :tags); `summary` is the delete's answer, {:deleted-ids [..] :failed [..]}.
   The hash rows among the deleted ids are patched out of the snapshot
   (`remove-stored!`). When the effect cannot be named exactly (no summary,
   no :deleted-ids, a failed delete that may still land, or a row read
   without its tags) every snapshot is dropped (`invalidate-stored!`).
   Returns nil."
  [scope entries summary]
  (let [deleted-ids (when (map? summary) (:deleted-ids summary))
        deleted     (set deleted-ids)]
    (if (or (nil? deleted-ids)
            (seq (:failed summary))
            (some #(and (contains? deleted (:id %)) (nil? (:tags %))) entries))
      (invalidate-stored!)
      (remove-stored! scope (hash-removals entries deleted-ids)))))

(defn drop-scope!
  "Drop every snapshot of `scope` and its worktrees, in every tier, for a
   deleter that removed the scope's rows wholesale (a purge). The next read
   of the scope loads what the store holds now. Returns nil."
  [scope]
  (patch-stored! scope nil nil))

;; =============================================================================
;; Single flight
;; =============================================================================

(def flight-wait-ms
  "How long a caller waits on another caller's computation of the same key
   before giving up with an exception."
  30000)

(defonce ^:private flights (atom {}))

(defn single-flight
  "Run `f` once for all concurrent callers of `k`.

   The first caller computes; callers arriving while it runs wait for its
   result, or rethrow its exception. Nothing is cached: once the flight lands
   the next caller computes afresh. A waiter that outlasts `flight-wait-ms`
   throws instead of hanging on a stuck leader."
  [k f]
  (let [p (promise)
        [before _] (swap-vals! flights (fn [m] (if (contains? m k) m (assoc m k p))))]
    (if-let [leader (get before k)]
      (let [v (deref leader flight-wait-ms ::timed-out)]
        (cond
          (= ::timed-out v)       (throw (ex-info "single-flight wait timed out"
                                                  {:key k :wait-ms flight-wait-ms}))
          (instance? Throwable v) (throw v)
          :else                   v))
      (try
        (let [v (f)]
          (deliver p v)
          v)
        (catch Throwable t
          (deliver p t)
          (throw t))
        (finally
          (swap! flights (fn [m] (if (identical? p (get m k)) (dissoc m k) m))))))))
