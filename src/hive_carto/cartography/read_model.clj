;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.read-model
  "A per-scope, in-memory catalog of carto snippet rows, for the reads that
   would otherwise scroll a whole scope out of the vector store on every call.

   `carto-search` with an ns-pattern, a glob or regex name, or :code-only?
   cannot push its filter to the store, so it scrolled every carto point in
   the scope (up to 200K) and filtered in process: seconds per call, repeated
   per agent. The rows it needs are tags only (qn, ns, form, visibility, file,
   line), no content and no vector, so one scroll can serve every such search
   on the scope until the scope is written again.

   FRESHNESS is the whole design, because a catalog that answers after a write
   would report code that no longer exists:

     - Every write to the :carto store goes through `vectordb-facade`, and the
       facade calls `note-write!` after each one: with the entry's project-id
       when it knows it, or with none, which invalidates every scope.
     - A catalog records the write generations of its scope BEFORE it scrolls.
       A write that lands during the scroll therefore makes the catalog invalid
       on its very next read instead of being silently missed.
     - `ttl-ms` bounds any writer that ever bypasses the facade.
     - At most `max-buckets` scopes are held; the least recently used goes.
     - An invalidated catalog is rebuilt in the background. Until the rebuild
       lands (and for at most `*stale-max-ms*`), reads answer from the previous
       catalog, marked :stale? with its :age-ms, so a read never blocks on a
       rebuild.

   Concurrent readers of a cold scope share one scroll (single flight)."
  (:require [hive-carto.cartography.staleness.stat-cache :as stat-cache]))

(def ttl-ms
  "Longest a catalog answers without being rebuilt, whatever the generations
   say."
  60000)

(def max-buckets
  "Scopes held at once."
  16)

;; =============================================================================
;; Write generations
;; =============================================================================

(defonce ^:private generations (atom {:global 0 :pids {}}))

(defn note-write!
  "Record a write to the :carto store. `project-id` nil means the writer could
   not name the scope (a delete by id), which invalidates every catalog.

   With `files` (the `file:` paths of every row the write touched), the write
   bumps only those files' epochs: a catalog of the scope keeps its other
   rows warm and re-reads just these files (`entries` with a :file-loader).
   Without `files` the whole scope is invalidated, as before."
  ([project-id] (note-write! project-id nil))
  ([project-id files]
   (let [fs (seq (distinct (filter string? files)))]
     (swap! generations
            (fn [g]
              (cond
                (and (some? project-id) fs)
                (reduce (fn [g f] (update-in g [:files (str project-id) f] (fnil inc 0)))
                        g fs)

                (some? project-id)
                (update-in g [:pids (str project-id)] (fnil inc 0))

                :else
                (update g :global inc)))))
   nil))

(defn- file-epochs
  "{pid {file epoch}} of `g` for the bucket `pids`. Pure."
  [g pids]
  (into {} (keep (fn [p] (when-let [m (get-in g [:files p])] [p m]))) pids))

(defn- dirty-files
  "The files whose epoch moved between `before` and `after` ({pid {file n}}),
   as a set. Pure."
  [before after]
  (into #{}
        (for [[p fm] after
              [f n]  fm
              :when (not= n (get-in before [p f]))]
          f)))

(defn- generation-of
  "The generations a catalog over `pids` depends on. Pure over `g`."
  [g pids]
  [(:global g) (mapv #(get-in g [:pids %] 0) pids)])

(defn generation-snapshot
  "The current write generations, as an opaque value for `generation-token`.
   Take it BEFORE reading the store."
  []
  @generations)

(defn generation-token
  "An opaque value that changes whenever the :carto store is written for any
   of `pids` (or for an unnamed scope), per-file writes included. The 2-arity
   reads it from a `generation-snapshot` taken earlier, so the pids an answer
   depends on can be named after the read while the generations are still
   those from before it. A cached answer is valid only while its token equals
   the current one."
  ([pids] (generation-token @generations pids))
  ([snapshot pids]
   (let [ps (vec (sort (map str (remove nil? pids))))]
     (conj (generation-of snapshot ps) (file-epochs snapshot ps)))))

;; =============================================================================
;; Catalog
;; =============================================================================

(defonce ^:private catalogs (atom {}))

(defn- bucket-key [pids] (vec (sort (map str pids))))

(defn- scope-valid?
  "The catalog `cached` is inside its TTL and no scope-wide write landed
   since it was built. File epochs are not consulted."
  [{:keys [generation built-at]} key now]
  (and built-at
       (< (- (long now) (long built-at)) (long ttl-ms))
       (= generation (generation-of @generations key))))

(defn- valid?
  "`scope-valid?` and no file of the scope was written since the build."
  [cached key now]
  (and (scope-valid? cached key now)
       (= (:files cached) (file-epochs @generations key))))

(defn- row-files
  "The `file:` paths an entry's :tags name."
  [entry]
  (into [] (keep (fn [t] (when (and (string? t) (.startsWith ^String t "file:"))
                           (subs t 5))))
        (:tags entry)))

(defn- same-file?
  "True when paths `a` and `b` name one file, one of them possibly relative to
   the project root (a write may note the stored, relative spelling while the
   catalog holds the decoded, absolute one)."
  [^String a ^String b]
  (or (= a b)
      (.endsWith a (str "/" b))
      (.endsWith b (str "/" a))))

(defn- touches?
  "True when `entry` lies in one of the files `dirty`."
  [dirty entry]
  (boolean (some (fn [f] (some #(same-file? f %) dirty)) (row-files entry))))

(defn- spell-like-catalog
  "Each of `dirty` as the catalog `rows` spell it (absolute), or nil when a
   relative path names no file the catalog holds, or more than one (a bucket
   over two projects holding the same relative path): there is then no single
   spelling a per-file read can be asked with, and the caller rebuilds the
   whole scope."
  [rows dirty]
  (let [held (into #{} (mapcat row-files) rows)]
    (reduce (fn [acc ^String d]
              (if (.startsWith d "/")
                (conj acc d)
                (let [ms (filterv #(same-file? d %) held)]
                  (if (= 1 (count ms))
                    (conj acc (first ms))
                    (reduced nil)))))
            [] dirty)))

(defn- evict-lru
  [m]
  (if (<= (count m) max-buckets)
    m
    (dissoc m (key (apply min-key (comp :used-at val) m)))))

(def ^:dynamic *stale-wait-ms*
  "How long a read of a scope whose catalog is invalid waits for the rebuild
   before it answers from the previous catalog instead."
  250)

(def ^:dynamic *stale-max-ms*
  "Oldest a previous catalog may be and still answer while it is rebuilt.
   Past it, a read waits for the rebuild."
  300000)

(defn- load-catalog!
  "Run `loader` for catalog `ckey` over bucket `bkey` and cache what it read,
   unless it answered nil (the store did not answer). The generations and file
   epochs are read BEFORE the loader runs. -> an `entries` answer with
   :cached? false."
  [ckey bkey limit loader]
  (let [g          @generations
        generation (generation-of g bkey)
        files      (file-epochs g bkey)
        built-at   (System/currentTimeMillis)
        loaded     (loader)
        rows       (vec loaded)
        entry      {:entries    rows
                    :truncated? (= (count rows) limit)
                    :generation generation
                    :files      files
                    :built-at   built-at
                    :used-at    built-at}]
    ;; Caching nil would serve an empty scope for a whole TTL after the store is back.
    (when (some? loaded)
      (swap! catalogs (fn [m] (evict-lru (assoc m ckey entry)))))
    (cond-> {:entries rows :truncated? (:truncated? entry) :cached? false}
      (nil? loaded) (assoc :unanswered? true))))

(defn- install-patch!
  "Replace the rows of the `dirty` files of `cached` with `fresh` and install
   the result under `ckey` unless another writer replaced `cached` first.
   -> the `entries` answer for the patched catalog."
  [ckey cached {:keys [dirty epoch n-files]} fresh]
  (let [rows  (into (into [] (remove #(touches? dirty %)) (:entries cached)) fresh)
        entry (assoc cached :entries rows :files epoch :used-at (System/currentTimeMillis))]
    (swap! catalogs (fn [m] (if (identical? (get m ckey) cached) (assoc m ckey entry) m)))
    {:entries       rows
     :truncated?    (:truncated? cached)
     :cached?       true
     :patched-files n-files}))

(defn- patch-catalog!
  "Bring the scope-valid catalog `cached` of `ckey` up to date by re-reading
   ONLY the files written since it was built: `file-loader` (fn [files] ->
   rows of those files, nil when the store did not answer) replaces their
   rows, and every other row stays as it was. The epochs are read BEFORE
   `file-loader` runs, so a write landing during the read dirties the file
   again. -> an `entries` answer with :cached? true and :patched-files n, or
   nil when the catalog cannot be patched (no file-loader, a path the
   catalog cannot spell, the store did not answer): the caller then rebuilds
   the whole scope as before."
  [ckey bkey cached file-loader]
  (let [epoch (when file-loader (file-epochs @generations bkey))
        dirty (when file-loader (dirty-files (:files cached) epoch))
        files (when (seq dirty) (spell-like-catalog (:entries cached) dirty))
        fresh (when (seq files) (try (file-loader files) (catch Throwable _ nil)))]
    (when (some? fresh)
      (install-patch! ckey cached {:dirty dirty :epoch epoch :n-files (count files)} fresh))))

(defonce ^:private refreshes (atom {}))

(defn- refresh!
  "The pending rebuild of catalog `ckey` as [promise started?]. The promise
   holds `(build)`'s answer, or the Throwable it raised. When no rebuild of
   `ckey` is running, starts `build` on a background thread and answers
   started? true. Otherwise answers the running rebuild's promise with
   started? false. A rebuild is unregistered before its promise is
   delivered, so a delivered promise is never joined."
  [ckey build]
  (let [p          (promise)
        [before _] (swap-vals! refreshes (fn [m] (if (contains? m ckey) m (assoc m ckey p))))]
    (if-let [running (get before ckey)]
      [running false]
      (do (future
            (let [v (try (build) (catch Throwable t t))]
              (swap! refreshes (fn [m] (if (identical? p (get m ckey)) (dissoc m ckey) m)))
              (deliver p v)))
          [p true]))))

(defn- servable?
  "True when the invalid catalog `cached` may still answer while it is rebuilt."
  [cached now]
  (boolean (and cached (< (- (long now) (long (:built-at cached))) (long *stale-max-ms*)))))

(defn- stale-answer
  "The `entries` answer of the previous catalog `cached`, marked :stale?."
  [cached now refresh-error]
  (cond-> {:entries    (:entries cached)
           :truncated? (:truncated? cached)
           :cached?    true
           :stale?     true
           :age-ms     (- (long now) (long (:built-at cached)))}
    refresh-error (assoc :refresh-error refresh-error)))

(defn- revalidate
  "Answer for the invalid but servable catalog `cached` of `ckey`. The read
   that starts the rebuild waits up to `*stale-wait-ms*` for it; a read that
   joins a running rebuild does not wait. Returns the rebuild's answer when it
   has landed and the store answered. Otherwise returns `cached` marked
   :stale?, and the rebuild keeps running in the background."
  [ckey cached build now]
  (let [[p started?] (refresh! ckey build)
        v            (deref p (if started? *stale-wait-ms* 0) ::pending)]
    (cond
      (= ::pending v)         (stale-answer cached now nil)
      (instance? Throwable v) (stale-answer cached now (or (ex-message v) (str (class v))))
      (:unanswered? v)        (stale-answer cached now :store-unanswered)
      :else                   v)))

(defn- rebuild
  "The load of catalog `ckey` over bucket `bkey`, as a thunk. When it runs
   and the held catalog is already valid (another rebuild landed after the
   caller read it), it answers that catalog and does not scroll again."
  [ckey bkey limit loader]
  (fn []
    (let [held (get @catalogs ckey)]
      (if (valid? held bkey (System/currentTimeMillis))
        {:entries (:entries held) :truncated? (:truncated? held) :cached? true}
        (load-catalog! ckey bkey limit loader)))))

(declare entries-with)

(defn entries
  "The snippet entries of the scope `pids`. A valid catalog answers directly.
   A catalog invalidated by a write or the TTL answers while it is rebuilt.
   With no catalog, the read runs `loader` (fn [] -> seq of entries), which is
   then cached.

   `limit` is the scroll limit `loader` runs with; a load that returns exactly
   that many rows is marked :truncated?.

   `source` names what `loader` reads from (the store query fn). It is part of
   the catalog's identity, so a catalog built through one store function never
   answers for another (a reloaded facade, a test's stub).

   PER-FILE INVALIDATION: `opts` may carry :file-loader (fn [files] -> rows of
   those files, nil when the store did not answer). A write noted with its
   files (`note-write!` 2-arity) then dirties only those files: the next read
   re-reads just them through :file-loader and keeps every other row warm
   (:patched-files n on the answer). A scope-wide write, the TTL, or a patch
   that cannot be made falls back to the whole-scope path below.

   STALE WHILE REVALIDATE: when the held catalog is invalid but younger than
   `*stale-max-ms*`, one background rebuild is started (shared by concurrent
   readers). The read that starts it waits at most `*stale-wait-ms*`; reads
   that join it do not wait. When the
   rebuild does not land in time, throws, or the store does not answer, the
   previous catalog answers with :stale? true and :age-ms (and :refresh-error
   on a failed rebuild). A read never blocks on rebuilding a catalog it
   already holds.

   With no servable catalog, the read loads synchronously; concurrent readers
   share one load (single flight). A `loader` that answers nil is the store
   NOT ANSWERING. That load is not cached and is marked :unanswered? true; the
   key is absent on every answered load.

   -> {:entries [entry ...] :truncated? bool :cached? bool
       [:stale? true :age-ms n] [:unanswered? true] [:patched-files n]}"
  ([pids limit loader] (entries-with pids limit loader {}))
  ([pids limit loader source] (entries-with pids limit loader {:source source})))

(defn- patched-entries
  "Single-flight per-file patch of the catalog of `ckey` (see
   `patch-catalog!`); nil when it cannot be patched."
  [ckey bkey file-loader]
  (stat-cache/single-flight
   [::patch ckey]
   #(let [held (get @catalogs ckey)
          now  (System/currentTimeMillis)]
      (cond
        (valid? held bkey now)
        {:entries (:entries held) :truncated? (:truncated? held) :cached? true}

        (scope-valid? held bkey now)
        (patch-catalog! ckey bkey held file-loader)))))

(defn entries-with
  "`entries` with its options in one map: :source (what `loader` reads
   from) and :file-loader (fn [files] -> rows of those files), the per-file
   patch path. Same answer shape as `entries`."
  [pids limit loader {:keys [source file-loader]}]
  (let [bkey   (bucket-key pids)
        ckey   [bkey source]
        now    (System/currentTimeMillis)
        cached (get @catalogs ckey)
        build  (rebuild ckey bkey limit loader)]
    (cond
      (valid? cached bkey now)
      (do (swap! catalogs assoc-in [ckey :used-at] now)
          {:entries (:entries cached) :truncated? (:truncated? cached) :cached? true})

      :else
      (or (when (scope-valid? cached bkey now) (patched-entries ckey bkey file-loader))
          (if (servable? cached now)
            (do (swap! catalogs (fn [m] (cond-> m (contains? m ckey) (assoc-in [ckey :used-at] now))))
                (revalidate ckey cached build now))
            (stat-cache/single-flight [::catalog ckey] build))))))

(def ^:private unanswered-rows
  "The empty answer of a store that did NOT answer, as opposed to `[]`, a
   store that answered with nothing."
  (with-meta [] {::unanswered? true}))

(defn empty-rows
  "The empty row vector for a direct store read that returned `loaded`: nil
   (the store did not answer) is marked so `unanswered?` can tell it from an
   answered empty."
  [loaded]
  (if (nil? loaded) unanswered-rows []))

(defn first-rows
  "The rows of the first of `reads` (direct store reads as thunks, tried in
   order, nil entries skipped) that answers with any. When none does, an empty
   vector that is marked unanswered if ANY tried read did not answer: a
   fallback scan past its deadline is as incomplete as a primary one."
  [& reads]
  (loop [reads (remove nil? reads), missed? false]
    (if-let [read (first reads)]
      (let [rows (read)]
        (if (seq rows)
          rows
          (recur (rest reads) (or missed? (nil? rows)))))
      (empty-rows (when-not missed? [])))))

(defn unanswered?
  "True when `catalog` (an `entries` answer, or nil) or `rows` (a direct read
   that went through `empty-rows`) records a store that did not answer. An
   empty result that is true here is INCOMPLETE, never 'the scope is empty'."
  [catalog rows]
  (boolean (or (:unanswered? catalog)
               (::unanswered? (meta rows)))))

(defn matching
  "The entries whose :tags contain every tag in `tags`, the conjunctive tag
   filter the store would have applied. Pure."
  [entries tags]
  (let [wanted (set tags)]
    (if (empty? wanted)
      entries
      (filterv (fn [e]
                 (let [have (set (:tags e))]
                   (every? have wanted)))
               entries))))

(defonce ^:private indexes (atom {}))

(defn indexed
  "The `entries` of the scope `pids` (a catalog's :entries) grouped by
   `key-fn` (entry -> key; nil keys are dropped), as {key [entry ...]}.

   Built once per catalog and memoized under [pids index-id], so a keyed
   lookup on a warm scope is a map get instead of a walk of every row. The memo
   is valid only while it was built from the IDENTICAL entries vector: a
   rebuilt catalog is a new vector, so freshness is the catalog's own. At most
   one index per (scope, index-id) is held, and at most `max-buckets` x 4 in
   all."
  [pids entries index-id key-fn]
  (let [k      [(bucket-key pids) index-id]
        cached (get @indexes k)]
    (if (and cached (identical? entries (:entries cached)))
      (:index cached)
      (let [idx (persistent!
                 (reduce (fn [m e]
                           (if-some [key (key-fn e)]
                             (assoc! m key (conj (get m key []) e))
                             m))
                         (transient {})
                         entries))]
        (swap! indexes (fn [m]
                         (assoc (if (< (count m) (* 4 max-buckets)) m {})
                                k {:entries entries :index idx})))
        idx))))

(defn positional-index
  "Like `indexed`, but over catalog POSITIONS and with an ordered key set:
   {:by-key {key [pos ...]} :keys (sorted-set key ...)}. Positions ascend
   within a key, so a reader that unions some keys' positions and sorts them
   reads its candidates in catalog order, the order a full walk of the
   catalog would have kept them in. `key-fn` must answer a non-nil String for
   every entry. Memoized per catalog exactly like `indexed`."
  [pids entries index-id key-fn]
  (let [k      [(bucket-key pids) index-id ::positional]
        cached (get @indexes k)]
    (if (and cached (identical? entries (:entries cached)))
      (:index cached)
      (let [by  (persistent!
                 (reduce (fn [m i]
                           (let [key (key-fn (nth entries i))]
                             (assoc! m key (conj (get m key []) i))))
                         (transient {})
                         (range (count entries))))
            idx {:by-key by :keys (into (sorted-set) (keys by))}]
        (swap! indexes (fn [m]
                         (assoc (if (< (count m) (* 4 max-buckets)) m {})
                                k {:entries entries :index idx})))
        idx))))

(defn clear!
  "Drop every catalog and forget every pending rebuild. Returns nil."
  []
  (reset! catalogs {})
  (reset! refreshes {})
  nil)

(defn snapshot
  "{scope-key {:rows n :age-ms n :truncated? bool}} for every held catalog."
  []
  (let [now (System/currentTimeMillis)]
    (into {}
          (map (fn [[[bkey _source] v]]
                 [bkey {:rows (count (:entries v))
                        :age-ms (- now (long (:built-at v)))
                        :truncated? (:truncated? v)
                        :valid? (valid? v bkey now)}]))
          @catalogs)))
