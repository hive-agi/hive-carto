;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.staleness
  "Cheap staleness + index-health markers for carto query results.

   A carto query answers from the stored index; when tracked files changed on
   disk since the last scan, the :file/:line it returns are stale, yet nothing
   in the answer says so. `marker` attaches
   `{:stale? bool :files-changed int :last-scan ts}` derived by comparing stored
   per-file content hashes against disk (NEVER a rescan).

   `index-health` answers the sibling question — how HEALTHY the index behind
   that answer is: `{:degraded? bool :call-edges int|nil :last-scan ts|nil}`
   projected from the last scan's stored result, so a 0 from a source-only scan
   (no call-graph edges) can announce itself instead of reading as absence.

   Contract (both):
     - A FRESH / HEALTHY scope carries the NEGATIVE marker (`:stale? false`,
       `:degraded? false`), not absence.
     - An UNSCANNED scope (no stored hashes / no finalized scan result) yields
       nil — 'unknown', which the caller renders as ABSENCE, kept distinct
       from 'fresh'.
     - Never throws: any probe failure yields nil (best-effort).
     - Each collaborator is injected through its own probe protocol, so a
       caller can substitute one without binding the concrete store."
  (:require [hive-carto.cartography.config :as config]
            [hive-carto.cartography.query :as query]
            [hive-dsl.result :as r]
            [hive-carto.cartography.staleness.stat-cache :as stat-cache]
            [clojure.string :as str]))

(defprotocol StalenessProbe
  "DIP seam over the stored-hash / on-disk-hash / last-scan collaborators, so a
   query handler can annotate staleness without binding the concrete store."
  (-report [this scope]
    "Return the staleness marker for `scope`, or nil when staleness is UNKNOWN
     (scope never scanned / no stored hashes).

     Always: `{:stale? bool :files-changed int :last-scan ts|nil}`.
     When the probe can name the changed files, also:
       :stale-files            [{:file path :change :modified|:deleted|:added}]
                               EVERY changed file; `scoped` decides how many an
                               answer names
       :stale-files-truncated  how many changed files a probe withheld from that
                               list (absent when it withheld none)
       :added-detection        the probe's own honesty flag for `:added` —
                               `\"ok\"` when it could distinguish a new file
                               from one it merely failed to track."))

(def max-named-stale-files
  "How many changed files the staleness marker NAMES before it summarises.

   The marker rides on every query result, so the list is a hint, not a
   manifest: enough to point at the file that is behind, small enough that a
   scope with a thousand dirty files does not swamp the answer. The count in
   `:files-changed` is always exact; `:stale-files-truncated` says how many
   were withheld."
  10)

(defrecord QueryStalenessProbe [stale-fn last-scan-fn]
  StalenessProbe
  (-report [_ scope]
    (let [pid   (config/canonical-project-id (config/resolve-scope-or-pwd scope))
          {:keys [total-tracked changed-count stale-files added-detection]}
          (stale-fn {:scope pid})]
      (when (pos? (long (or total-tracked 0)))
        (cond-> {:stale?        (pos? (long (or changed-count 0)))
                 :files-changed (long (or changed-count 0))
                 :last-scan     (r/rescue nil (last-scan-fn pid))}
          (seq stale-files)       (assoc :stale-files (vec stale-files))
          (some? added-detection) (assoc :added-detection added-detection))))))

(defn- cites?
  "True when changed-file PATH is the file an answer row names as FILE: the
   same path, or FILE a trailing run of PATH's segments (rows may carry a
   root-relative file). Pure."
  [path file]
  (let [p (str path) f (str file)]
    (and (not (str/blank? f))
         (or (= p f) (str/ends-with? p (str "/" f))))))

(defn scoped
  "Project a full staleness REPORT onto one answer. Pure; nil for nil.

   ANSWER-FILES nil: the scope-wide hint, naming the first
   `max-named-stale-files` changed files and counting the rest under
   :stale-files-truncated.

   ANSWER-FILES a collection (empty included): only the changed files the
   answer cites are named, and :answer-stale? says whether it cites any.
   :answer-stale? is omitted when the report cannot name every changed file,
   since an unnamed file may be one the answer cites. :stale? and
   :files-changed stay scope-wide either way."
  [report answer-files]
  (when report
    (let [files     (:stale-files report)
          withheld  (long (or (:stale-files-truncated report) 0))
          base      (dissoc report :stale-files :stale-files-truncated)]
      (if (nil? answer-files)
        (let [named (into [] (take max-named-stale-files) files)
              held  (+ withheld (- (count files) (count named)))]
          (cond-> base
            (seq named) (assoc :stale-files named)
            (pos? held) (assoc :stale-files-truncated held)))
        (let [cited    (filterv (fn [{:keys [file]}] (some #(cites? file %) answer-files)) files)
              complete (or (zero? (long (or (:files-changed report) 0)))
                           (and (seq files) (zero? withheld)))]
          (cond-> base
            (seq cited)            (assoc :answer-stale? true
                                          :stale-files (into [] (take max-named-stale-files) cited))
            (and (empty? cited) complete) (assoc :answer-stale? false)))))))

(defn- relative-to
  "PATH relative to ROOT when it lies under it, else PATH. Pure."
  [root path]
  (let [p (str path)
        r (when-not (str/blank? root) (if (str/ends-with? root "/") root (str root "/")))]
    (if (and r (str/starts-with? p r)) (subs p (count r)) p)))

(defn answer-marker
  "Staleness marker for ONE answer, or nil when the answer is unaffected.

   REPORT is a `-report` map (nil = unknown); ANSWER-FILES the files the
   answer's target and rows live in (absolute or root-relative); ROOT the
   directory paths are made relative to. Returns:
     {:stale-files [path ...]}  the changed files the answer cites, relative,
                                at most `max-named-stale-files` (plus
                                :stale-files-truncated n when more)
     {:unnamed-changes n}       nothing cited, but the report could not name
                                n changed files, so the answer is unverified
     nil                        otherwise. Pure."
  [report answer-files root]
  (let [changed  (long (or (:files-changed report) 0))
        files    (:stale-files report)
        withheld (long (or (:stale-files-truncated report) 0))
        unnamed  (if (seq files) withheld changed)
        cited    (into [] (comp (keep (fn [{:keys [file]}]
                                        (when-let [f (some #(when (cites? file %) %) answer-files)]
                                          (if (str/starts-with? (str f) "/")
                                            (relative-to root file)
                                            (str f)))))
                                (distinct))
                       files)
        named    (into [] (take max-named-stale-files) (sort cited))]
    (cond
      (zero? changed) nil
      (seq named)     (cond-> {:stale-files named}
                        (> (count cited) (count named))
                        (assoc :stale-files-truncated (- (count cited) (count named))))
      (pos? unnamed)  {:unnamed-changes unnamed})))

(defn- scan-state
  "Scan-state snapshot map for `scope` via the `handlers.core/scan-state-snapshot`
   seam (lazy-resolved to dodge a load cycle through handlers.core), or nil when
   the seam is unavailable / on any error."
  [scope]
  (r/rescue nil
    (when-let [snap (requiring-resolve
                     'hive-carto.cartography.handlers.core/scan-state-snapshot)]
      (snap scope))))

(defn- default-last-scan
  "Last completed-scan epoch-ms for `scope` via the scan-state snapshot, or nil."
  [scope]
  (:finished-at (scan-state scope)))

(defn query-stale-cheap
  "`query/query-stale` for the per-read staleness marker: the same comparison
   and the same honesty flags, computed through `staleness.stat-cache`.

     - a file whose (mtime, size) is unchanged is not re-hashed,
     - the stored-hash map is a snapshot every hash write patches in place,
       keyed by the canonical scope the writers name,
     - concurrent callers on one scope and tier share a single computation.

   The first two never answer fresh about a changed file (see the stat-cache
   docstring for the racy window). The third can hand a caller the answer to
   a computation that started up to one sweep before it asked."
  [{:keys [scope hash-tag] :as opts}]
  (stat-cache/single-flight
   [::query-stale scope hash-tag]
   (fn []
     (query/query-stale
      (assoc opts
             :hash-fn stat-cache/stat-hash
             :stored-hashes-fn (fn [o]
                                 (stat-cache/stored-hashes
                                  query/get-stored-hashes
                                  (assoc o :cache-scope (r/rescue scope (config/canonical-project-id scope))))))))))

(defn default-probe
  "Production probe: the hash comparison of `query/query-stale`, computed
   through `query-stale-cheap`, plus the scan-state ts."
  []
  (->QueryStalenessProbe query-stale-cheap default-last-scan))

(defonce ^{:doc "The probe `marker` uses when the caller names none, or nil for
   the hashing default. An atom, read at CALL time, so a host may install a
   cheaper probe after carto's namespaces have already loaded."
           :private true}
  installed
  (atom nil))

(defn install-probe!
  "Install `probe` as the one `marker` consults when given none. Returns it.

   The DIP swap point for staleness: a host gains a cheaper freshness answer
   by installing behaviour, not by editing the query path. A probe that
   answers nil for a scope it cannot prove fresh is deferred past, so an
   installed probe NARROWS cost without narrowing coverage."
  [probe]
  (reset! installed probe)
  probe)

(defn active-probe
  "The installed probe, or `default-probe` when none is installed."
  []
  (or @installed (default-probe)))

(defn marker
  "Best-effort scope-wide staleness marker for `scope` (see `scoped`), or nil
   when unknown / on any error. A query must never fail because the staleness
   probe could not run. The 1-arity reads `active-probe` at CALL time. A
   per-answer marker is `answer-marker`."
  ([scope] (marker (active-probe) scope))
  ([probe scope]
   (r/rescue nil (scoped (-report probe scope) nil))))

(defprotocol IndexHealthProbe
  "DIP seam over the per-scope scan-state collaborator, so a read handler can
   report the HEALTH of the index it answered from without binding the store."
  (-index-health [this scope]
    "Return `{:degraded? bool :call-edges int|nil :last-scan ts|nil}` for
     `scope`, or nil when health is UNKNOWN (no finalized scan result)."))

(def starved-density-floor
  "Call-edges per indexed snippet below which a scope's edge layer is reported
   STARVED rather than merely sparse.

   A healthy full scan of hive-carto stored {:call-edges 60085 :snippets 17935}
   = 3.35. The floor sits an order of magnitude under that, so it fires on a
   genuinely trickle-populated edge layer and not on a legitimately sparse
   project. Only a FULL scan's stored result is measured against it — see
   `ScanStateIndexProbe`."
  0.5)

(defrecord ScanStateIndexProbe [snapshot-fn]
  IndexHealthProbe
  (-index-health [_ scope]
    (let [pid    (config/canonical-project-id (config/resolve-scope-or-pwd scope))
          state  (snapshot-fn pid)
          result (:result state)]
      ;; A delta-gate SKIP stores a result carrying no :degraded key, so it
      ;; cannot answer for the index the earlier scan actually left behind.
      (when (and result (not (:skipped result)))
        (let [edges    (:call-edges result)
              snippets (:snippets result)
              ;; An incremental row describes ONLY the files that changed, so
              ;; its edges/snippets ratio is not the scope's density. Reporting
              ;; it would make a 2-file delta look like the whole index.
              full?    (and (not= :incremental (:route result))
                            (number? edges)
                            (number? snippets)
                            (pos? snippets))
              density  (when full? (double (/ edges snippets)))]
          ;; :degraded is the ONE health verdict, keyed by a REASON: the Clojure
          ;; tier writes :source-only (call edges absent), the polyglot tier
          ;; :providers-crashed (a language provider could-not-look). Any
          ;; non-nil reason means the index is blind in some dimension, so a 0
          ;; from it is `could not look`, never `nothing to find`. Reading the
          ;; presence of a reason — not one specific value — keeps this a single
          ;; source: a new degradation reason needs no edit here.
          {:degraded?    (boolean (:degraded result))
           :degraded     (:degraded result)
           :warnings     (when (:degraded result) (:warnings result))
           :log-path     (:log-path result)
           :call-edges   edges
           :snippets     snippets
           :edge-density density
           :starved?     (when density (< density starved-density-floor))
           :last-scan    (:finished-at state)})))))

(defn default-index-probe
  "Production probe: the last scan's stored result, read through the same
   lazy-resolved `handlers.core/scan-state-snapshot` seam as `default-probe`."
  []
  (->ScanStateIndexProbe scan-state))

(defn index-health
  "Best-effort health of the index `scope` is answered FROM, or nil when unknown
   / on any error. A query must never fail because the health probe could not run.

   Contract:
     - `{:degraded? true ...}` — the last scan indexed SOURCE-ONLY: its
       call-graph edges are ABSENT, so a 0 from a relation query is BLIND.
     - `{:degraded? false ...}` — the NEGATIVE report, not absence.
     - nil — UNKNOWN (no finalized scan result), kept distinct from healthy.
     - `:call-edges` is the edge count that scan wrote, `:snippets` the form
       count, `:last-scan` its finish ts.
     - `:edge-density` is call-edges per snippet, and `:starved?` whether it
       falls under `starved-density-floor`. Both are nil when the stored result
       is an INCREMENTAL row, whose ratio describes the delta and not the scope
       — nil here is UNKNOWN density, never healthy density."
  ([scope] (index-health (default-index-probe) scope))
  ([probe scope]
   (r/rescue nil (-index-health probe scope))))
