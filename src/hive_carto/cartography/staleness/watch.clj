;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.staleness.watch
  "Staleness as an EVENT PROJECTION: a dirty set fed by observed events and
   read at query time, instead of hashing every tracked file per query.

   Two events already on the bus carry everything this needs:

     [:file/changed        {:file path :type :modify|:create|:delete}]  hive-hot
     [:carto/scan-finished {:project-id id :root path}]                 carto

   The first marks a path dirty; the second prunes the paths a scan has since
   reconciled. Neither event is OWNED here. Both are read through
   `hive.events.observer`, which runs after the handler, is isolated from it,
   and never replaces it, so nothing else on the bus changes behaviour because
   this namespace loaded.

   CONTRACT, and the reason the namespace is shaped this way:

   `-report` answers nil (UNKNOWN, defer to another probe) unless it can PROVE
   the projection is complete for the scope. Complete means all of:

     - an observer is registered, and
     - it has been observing since BEFORE the scope's last scan started, and
     - the scope's root lies under a directory the watcher actually covers.

   Fail any one and `:stale? false` would be an invention rather than a
   measurement, which is the single answer a staleness probe must never make
   up. The third condition is the load-bearing one on this machine: the
   watcher covers addon source dirs, so most scopes are NOT covered, and a
   probe that skipped the check would report every unwatched scope as
   permanently clean.

   Pruning keys on the scan's `:started-at`, never its `:finished-at`. A file
   written while a scan is running may not have been read by that scan, so an
   entry from that window SURVIVES the prune and the scope stays dirty until a
   later scan covers it. That trades a wasted rescan for never answering
   fresh about a file the scan may have missed."
  (:require [clojure.string :as str]
            [hive-carto.cartography.config :as config]
            [hive-carto.cartography.staleness :as st]
            [hive-dsl.result :as r]
            [hive.events.observer :as observer]))

;; =============================================================================
;; The projection
;; =============================================================================

(def observer-id
  "Registry id for the observer. Registering the same id replaces it, so
   `start!` is idempotent."
  ::dirty-projection)

(defonce ^:private projection
  (atom {:observing-since nil :dirty {}}))

(defn- absolute
  "`path` as a canonical absolute path, or nil when it does not resolve."
  [path]
  (when (string? path)
    (r/rescue nil (.getCanonicalPath (java.io.File. ^String path)))))

(defn- under?
  "True when `path` lies inside `root`."
  [root path]
  (boolean (and root path (str/starts-with? path (str root java.io.File/separator)))))

(defn- mark-dirty
  [m path change-type at]
  (if-let [p (absolute path)]
    (assoc-in m [:dirty p] {:type change-type :at at})
    m))

(defn- prune
  "Drop dirty entries under `root` that were recorded before `before`."
  [m root before]
  (update m :dirty
          #(into {} (remove (fn [[p {:keys [at]}]]
                              (and (under? root p) (< (long at) (long before)))))
                 %)))

(defn snapshot
  "The current projection: `{:observing-since ts|nil :dirty {path entry}}`."
  []
  @projection)

(defn reset-projection!
  "Forget every dirty entry and cached coverage verdict, and stop claiming to
   observe. For tests and for a host that has torn the watcher down."
  []
  (reset! projection {:observing-since nil :dirty {} :coverage {}})
  nil)

;; =============================================================================
;; Collaborators, each injectable
;; =============================================================================

(defn default-scan-times
  "`{:started-at ts :finished-at ts}` for `project-id` from carto's scan state,
   or nil. Lazy-resolved so this namespace does not load handlers.core."
  [project-id]
  (r/rescue nil
    (when-let [snap (requiring-resolve
                     'hive-carto.cartography.handlers.core/scan-state-snapshot)]
      (select-keys (snap project-id) [:started-at :finished-at]))))

(defn watched-dirs
  "Canonical paths (dirs, or single files such as deps.edn) the RUNNING file
   watcher emits :file/changed for, or nil when no watcher is running.

   This reads what the watcher EMITS (`:watch-dirs` of hive-hot's
   watcher-status), never what clj-reload RELOADS (`hive-hot.core/status`
   :dirs). The two differ by design, and an earlier version read the reload
   set: measured 2026-10-23 it reported 49 dirs while no watcher was running at
   all, which is evidence of nothing. Soft-resolved: hive-carto does not depend
   on hive-hot."
  []
  (r/rescue nil
    (when-let [status (requiring-resolve 'hive-hot.core/watcher-status)]
      (when-let [st (status)]
        (some->> (or (:watch-dirs st) (:dirs st)) (keep absolute) seq vec)))))

(defn- covers?
  "True when watched path `d` covers tracked file `p`: `p` IS `d` (a watched
   single file) or lies under it (a watched dir)."
  [d p]
  (or (= d p) (under? d p)))

(defn paths-covered?
  "True when EVERY path in `paths` is covered by some path in `dirs` -- a
   watched directory it lies under, or a watched single file it equals.

   CONTAINING a watched dir is not coverage, and getting this wrong is how the
   projection becomes a false-fresh oracle. Measured 2026-09-06: the watcher
   covers `hive-carto/src`, and 801 of the scope's 1282 tracked files live
   outside it, mostly under `test/`. An earlier version of this predicate
   accepted the scope because it CONTAINED a watched dir, and duly reported a
   scope with a modified `.clj-kondo/` file as clean while the hashing probe
   reported it stale.

   Empty `paths` is NOT covered: nothing tracked proves nothing. Neither is an
   empty `dirs`: no watcher means no evidence.

   The 2-arity is pure, which is the whole point -- the predicate that decides
   whether the projection may speak must be checkable without a watcher."
  ([paths] (paths-covered? (watched-dirs) paths))
  ([dirs paths]
   (boolean (and (seq dirs)
                 (seq paths)
                 (every? (fn [p] (some #(covers? % p) dirs)) paths)))))

(defn tracked-roots
  "The watch paths that cover `paths` (tracked files) of a scope rooted at
   `root`: one entry per top-level child of `root` that holds a tracked file --
   the DIRECTORY for a nested file (`root/test`), the FILE itself for a file at
   the root (`root/deps.edn`). Watching a root-level file rather than `root`
   keeps the watcher off build output, .git and every untracked tree. A tracked
   path outside `root` contributes nothing, so such a scope stays uncovered
   rather than being reported as covered. Pure; sorted; each once."
  [root paths]
  (when-let [root (absolute root)]
    (let [prefix (str root java.io.File/separator)]
      (into (sorted-set)
            (keep (fn [p]
                    (when-let [p (absolute p)]
                      (when (str/starts-with? p prefix)
                        (let [rel (subs p (count prefix))
                              i   (str/index-of rel java.io.File/separator)]
                          (if i (str prefix (subs rel 0 i)) p))))))
            paths))))

(defn default-watch-roots!
  "Ask the running watcher to EMIT for `roots` without reloading them, under
   carto's own claim. Soft-resolved port into hive-hot's emit-only watch set
   (`add-watch-dirs!`); a host without it answers nil and the projection simply
   keeps deferring, as it did before."
  [roots]
  (r/rescue nil
    (when (seq roots)
      (when-let [add! (requiring-resolve 'hive-hot.core/add-watch-dirs!)]
        (add! {:dirs (vec roots) :owner ::staleness-projection})))))

(defn default-tracked-paths
  "Every file path carto tracks for `project-id`, or nil. Lazy-resolved so this
   namespace does not force the query layer at load."
  [project-id]
  (r/rescue nil
    (when-let [stored (requiring-resolve
                       'hive-carto.cartography.query/get-stored-hashes)]
      (keys (stored {:scope project-id})))))

(defn cached-covered?
  "The coverage verdict for `project-id`, usable for its CURRENT scan: true
   only when it was covered at its last observed scan AND has been covered
   continuously since before that scan's `:started-at`.

   Coverage can be acquired mid-life: the projection registers a scope's roots
   with the watcher when a scan finishes, and the window before that
   registration was never watched. `:covered-since` rules that window out, so
   the first scan after registration still defers and the next one speaks.

   nil when no verdict was recorded, which the probe reads as UNKNOWN. Decided
   ONCE per scan rather than per query because deciding it means reading the
   tracked set, the single most expensive part of the hashing probe it exists
   to avoid (342 ms of 508 ms, measured)."
  ([project-id] (cached-covered? default-scan-times project-id))
  ([scan-times-fn project-id]
   (let [snap (snapshot)
         v    (get-in snap [:coverage project-id])]
     (when (some? v)
       (let [since (get-in snap [:covered-since project-id])
             start (:started-at (scan-times-fn project-id))]
         (boolean (and (true? v) since start (<= (long since) (long start)))))))))

;; =============================================================================
;; The observer
;; =============================================================================

(defn- record-coverage
  "Projection `m` with `project-id`'s verdict set to `covered?` at time `now`.
   `:covered-since` keeps the EARLIEST moment of an unbroken run of positive
   verdicts and is dropped by a negative one."
  [m project-id covered? now]
  (let [was? (true? (get-in m [:coverage project-id]))]
    (cond-> (assoc-in m [:coverage project-id] covered?)
      (and covered? (not was?)) (assoc-in [:covered-since project-id] now)
      (not covered?)            (update :covered-since dissoc project-id))))

(defn- observe!
  [{:keys [scan-times-fn tracked-paths-fn watched-dirs-fn watch-roots-fn]} context]
  (let [[event-id data] (get-in context [:coeffects :event])
        now (System/currentTimeMillis)]
    (case event-id
      :file/changed
      (swap! projection mark-dirty (:file data) (:type data :modify)
             (or (:timestamp data) now))

      :carto/scan-finished
      (let [{:keys [project-id root]} data
            root (or (absolute root)
                     (absolute (r/rescue nil (config/scope->project-dir project-id))))
            ;; started-at, never finished-at: see the ns docstring.
            before (or (:started-at (scan-times-fn project-id)) now)
            ;; A scan is the one moment when reading the tracked set is already
            ;; affordable: read ONCE here for both coverage and registration.
            paths (vec (keep absolute (tracked-paths-fn project-id)))
            ;; Judged on what the watcher emitted for BEFORE this call
            ;; registers anything: roots added now were not watched during the
            ;; scan that just finished.
            covered? (paths-covered? (watched-dirs-fn) paths)]
        (when root (swap! projection prune root before))
        (swap! projection record-coverage project-id covered?
               (if covered? (or (get-in @projection [:covered-since project-id]) now) now))
        (when (and root (not covered?) (seq paths))
          (watch-roots-fn (tracked-roots root paths))))

      nil)))

(defn start!
  "Register the observer and begin projecting. Returns `observer-id`.

   Idempotent by id, but the observing-since stamp is RESET on every call: a
   restart is a gap, and a gap must invalidate the completeness proof rather
   than inherit the previous window's. Cached coverage is dropped with it,
   since a verdict recorded before the gap proves nothing about it.

   Injectable deps: :scan-times-fn :tracked-paths-fn :watched-dirs-fn
   :watch-roots-fn (see the default-* fns)."
  ([] (start! {}))
  ([deps]
   (let [deps (merge {:scan-times-fn    default-scan-times
                      :tracked-paths-fn default-tracked-paths
                      :watched-dirs-fn  watched-dirs
                      :watch-roots-fn   default-watch-roots!}
                     (if (fn? deps) {:scan-times-fn deps} deps))]
     (reset! projection {:observing-since (System/currentTimeMillis)
                         :dirty {} :coverage {}})
     (observer/register-observer!
      (observer/on-events observer-id
                          #{:file/changed :carto/scan-finished}
                          (partial observe! deps)))
     observer-id)))

(defn stop!
  "Deregister the observer and stop claiming to observe. Returns nil."
  []
  (observer/remove-observer! observer-id)
  (swap! projection assoc :observing-since nil)
  nil)

(defn observing?
  "True when an observer is registered and the projection is being fed."
  []
  (some? (:observing-since (snapshot))))

;; =============================================================================
;; The probe
;; =============================================================================

(defrecord WatchedStalenessProbe [snapshot-fn scan-times-fn covered?-fn]
  st/StalenessProbe
  (-report [_ scope]
    (r/rescue nil
      (let [{:keys [observing-since dirty]} (snapshot-fn)
            pid (config/canonical-project-id (config/resolve-scope-or-pwd scope))
            root (absolute (r/rescue nil (config/scope->project-dir pid)))
            {:keys [started-at finished-at]} (scan-times-fn pid)]
        (when (and observing-since root started-at
                   (<= (long observing-since) (long started-at))
                   (true? (covered?-fn pid)))
          (let [changed (into []
                              (comp (filter (fn [[p _]] (under? root p)))
                                    (map (fn [[p {:keys [type]}]]
                                           {:file p :change type})))
                              dirty)
                named (into [] (take st/max-named-stale-files) changed)
                held (- (count changed) (count named))]
            (cond-> {:stale?        (pos? (count changed))
                     :files-changed (count changed)
                     :last-scan     finished-at
                     :added-detection "ok"}
              (seq named) (assoc :stale-files named)
              (pos? held) (assoc :stale-files-truncated held))))))))

(defrecord FallbackStalenessProbe [probes]
  st/StalenessProbe
  (-report [_ scope]
    (some (fn [p] (r/rescue nil (st/-report p scope))) probes)))

(defn watched-probe
  "Production watched probe over the live projection."
  []
  (->WatchedStalenessProbe snapshot default-scan-times cached-covered?))

(defn probe
  "The watched probe, falling back to `hive-carto.cartography.staleness`'s
   hashing probe wherever the projection cannot prove itself complete.

   This is the value a host installs: identical answers to the hashing probe
   alone, reached without the filesystem sweep on every scope the watcher
   actually covers."
  []
  (->FallbackStalenessProbe [(watched-probe) (st/default-probe)]))

(defn install!
  "Post-init hook: begin observing and install the fallback probe.

   Never throws. carto must initialize whether or not an event bus or a file
   watcher is present, and with neither the installed probe simply defers to
   the hashing one on every scope, which is the behaviour that existed before
   this namespace did."
  []
  (r/rescue {:installed? false}
    (start!)
    (st/install-probe! (probe))
    {:installed?   true
     :observing?   (observing?)
     :watched-dirs (count (or (watched-dirs) []))}))
