;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.detectors.churn
  "Churn-weighted hotspot ranking at the FILE level.

   Algorithm
   ---------
   1. Enumerate every def in `:scope` via `cq/carto-search` and project
      each row to its source `:file`. Distinct files become the universe.
   2. Run ONE `git log --since=<N>.days.ago --name-only --pretty=format:%H`
      (default N = 90) over the repo root, count distinct commits per
      repo-relative path (`parse-name-only-log`, pure), and join those
      counts to the indexed files by absolute path (`churn-for-files`).
      The repo root is resolved by `resolve-repo-root`.
      Any git failure (missing repo, untracked file, IO error) counts as
      0 churn — never propagated as an exception.
   3. LOC = newline-counted size of the file. Empty / unreadable files
      score 0.
   4. score = churn * LOC. Files with score = 0 are dropped (no signal).
   5. confidence = (min 1.0 (/ score 5000.0)) — small / cold files clamp
      near zero, big hot files saturate at 1.0.

   Granularity
   -----------
   This detector is FILE-grained; sibling detectors are def-and-form-
   grained. To keep the canonical `:qn` slot populated, we synthesize
     :qn = \"<ns-of-first-def-in-file>/__file__\"
   The `__file__` placeholder is a sentinel: callers that want to jump
   to a navigable form should fall back to (:file r) + line 1.

   Output shape (per `core/register!` contract)
     {:qn :file :line :reason :confidence :churn :loc :score}

   Confidence scoring
   ------------------
     score = 0       -> entry dropped
     score in (0, 5000) -> linear ramp 0 -> 1
     score >= 5000   -> 1.0 (saturated; hot + huge)

   The detector tolerates missing carto-store data and missing git: an
   empty scope or a non-git repo-root yields `[]` rather than throwing."
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.string :as str]
            [hive-carto.carto-editing.queries :as cq]
            [hive-carto.cartography.detectors.core :as core]
            [hive-dsl.result :refer [rescue]]
            [hive-shape.fs.source-exts :as ext]
            [hive-carto.cartography.path-anchor :as anchor]
            [hive-carto.cartography.admission :as admission]))

;; =============================================================================
;; Pure helpers (testable without git)
;; =============================================================================

(defn- ns-of
  "Return the namespace portion of a qualified name `ns/name`, or nil
   when the qn is malformed / unqualified."
  [qn]
  (when (and qn (string? qn))
    (when-let [i (str/last-index-of qn "/")]
      (subs qn 0 i))))

(defn score-fn
  "Pure scoring kernel: churn * LOC. Non-numeric / negative inputs collapse
   to 0 — score must never be negative."
  [churn loc]
  (let [c (if (and (number? churn) (>= churn 0)) (long churn) 0)
        l (if (and (number? loc)   (>= loc   0)) (long loc)   0)]
    (* c l)))

(defn clamp-confidence
  "Normalize `score` into [0.0, 1.0] by dividing by `max-score` and
   clamping. Non-positive max defaults to 1.0 to avoid div-by-zero. A
   non-numeric score collapses to 0.0."
  [score max-score]
  (let [m (if (and (number? max-score) (pos? max-score))
            (double max-score)
            1.0)
        s (if (number? score) (double score) 0.0)
        r (/ s m)]
    (cond
      (Double/isNaN r) 0.0
      (< r 0.0)        0.0
      (> r 1.0)        1.0
      :else            (double r))))

(def ^:private default-max-score
  "Score saturation point: above this, confidence clamps to 1.0."
  5000.0)

(defn rows->candidates
  "Pure helper: given a map `file->{:churn n :loc m}` and an optional map
   `file->qn` (used to derive the synthesized :qn), return a vector of
   canonical detector rows sorted by :confidence DESC.

   Rows whose computed score is 0 are dropped. Confidence is normalized
   by `default-max-score` (5000) unless caller supplies `:max-score`."
  ([file->stats]
   (rows->candidates file->stats {} {}))
  ([file->stats file->qn]
   (rows->candidates file->stats file->qn {}))
  ([file->stats file->qn {:keys [max-score since-days]
                          :or   {max-score  default-max-score
                                 since-days 90}}]
   (->> file->stats
        (keep (fn [[file {:keys [churn loc]}]]
                (let [score (score-fn churn loc)]
                  (when (pos? score)
                    (let [conf  (clamp-confidence score max-score)
                          ns'   (when-let [qn (get file->qn file)]
                                  (ns-of qn))
                          qn-out (str (or ns' "unknown") "/__file__")]
                      {:qn         qn-out
                       :file       file
                       :line       1
                       :reason     (str "Hotspot: " churn
                                        " commits in last " since-days
                                        "d x " loc " LOC = " score)
                       :confidence conf
                       :churn      churn
                       :loc        loc
                       :score      score})))))
        (sort-by :confidence >)
        vec)))

;; =============================================================================
;; LOC + git churn (impure — wrapped in try/catch, never propagate)
;; =============================================================================

(defn- file-loc
  "Line count of `path`. Returns 0 on any IO failure or when the file
   is missing. Counts trailing newlines like `wc -l` (a final unterminated
   line still counts)."
  [path]
  (rescue 0
    (let [f (io/file path)]
          (if (and f (.isFile f))
            (with-open [r (io/reader f)]
              (count (line-seq r)))
            0))))

(def ^:private commit-hash-re
  "A `--pretty=format:%H` header line: a full SHA-1 (40) or SHA-256 (64)
   object name."
  #"^[0-9a-f]{40}(?:[0-9a-f]{24})?$")

(defn parse-name-only-log
  "Pure parser for the output of
     `git log --pretty=format:%H --name-only`.
   Returns `{repo-relative-path -> distinct-commit-count}`.

   Each commit is a hash header line followed by the paths it touched.
   Blank separator lines are skipped; a commit header with no paths (a
   merge whose combined diff is empty) contributes nothing; a
   path listed twice under one commit, or a commit header repeated, still
   counts once per distinct commit. Path lines seen before any header are
   ignored. nil / blank input yields `{}`."
  [out]
  (loop [lines  (str/split-lines (or out ""))
         commit nil
         acc    {}]
    (if-let [[line & more] (seq lines)]
      (let [l (str/trim line)]
        (cond
          (str/blank? l)                (recur more commit acc)
          (re-matches commit-hash-re l) (recur more l acc)
          (nil? commit)                 (recur more commit acc)
          :else                         (recur more commit
                                               (update acc l (fnil conj #{}) commit))))
      (update-vals acc count))))

(defn- git-churn-by-path
  "ONE `git log` over `repo-root` covering the last `since-days`.
   Returns `{repo-root-relative-path -> commit-count}`; `--relative`
   scopes paths to `repo-root` even when it is a subdirectory of the
   git toplevel. `--diff-merges=dense-combined` lists a merge's path only
   when the merge result differs from EVERY parent — the same merges the
   per-file `git log -- <path>` history simplification counts, so counts
   stay identical to the old one-call-per-file run. Any git failure
   (non-zero exit, IO error, missing repo) yields `{}` — every file then
   reads as 0 churn."
  [since-days repo-root]
  (rescue {}
    (let [{:keys [exit out]} (shell/sh "git" "-c" "core.quotePath=false" "log"
                                       (str "--since=" since-days ".days.ago")
                                       "--name-only" "--relative"
                                       "--diff-merges=dense-combined"
                                       "--pretty=format:%H"
                                       :dir (str repo-root))]
      (if (zero? exit)
        (parse-name-only-log out)
        {}))))

(defn- canonical
  "Canonical absolute path of `p`, or `p` itself when it cannot be resolved."
  [p]
  (rescue p (.getCanonicalPath (io/file (str p)))))

(defn churn-for-files
  "Pure join: map each absolute path in `files` to its commit count in
   `rel->churn` (keys relative to `repo-root`). Paths are compared in
   canonical form so a symlinked or `..`-bearing root still joins.
   Unknown files read as 0."
  [files rel->churn repo-root]
  (let [root    (canonical repo-root)
        abs->ch (into {}
                      (map (fn [[rel n]] [(canonical (str root "/" rel)) n]))
                      rel->churn)]
    (into {}
          (map (fn [f] [f (get abs->ch (canonical f) 0)]))
          files)))

(defn- qn->file
  "Resolve `qn`'s namespace to its on-disk source path under `project-dir`.
   Stat-only — no file read, no parse. Returns the first existing
   src|test path among `.clj`, `.cljc`, `.cljs`. nil when no candidate
   resolves (e.g. cross-project qns or generated namespaces).

   Mirrors the candidate-resolution arm of `cq/snippet->location` but
   without the `extract-form` parse: the churn detector only needs the
   file, not the form's line. Skipping the parse drops a 5000-file IO
   storm off the carto-search budget."
  [qn project-dir]
  (when (and (string? qn) (string? project-dir))
    (when-let [slash-idx (str/last-index-of qn "/")]
      (let [ns-name (subs qn 0 slash-idx)
            ns-path (-> ns-name
                        (str/replace "." "/")
                        (str/replace "-" "_"))]
        (some (fn [[root ext]]
                (let [candidate (str project-dir "/" root "/" ns-path ext)
                      f         (io/file candidate)]
                  (when (and f (.isFile f)) candidate)))
              (for [root ["src" "test"]
                    e    ext/tracked-source-exts]
                [root e]))))))

;; =============================================================================
;; Carto adapter — enumerate rows + collect file stats
;; =============================================================================

(defn- enumerate-rows
  "Enumerate every def in `scope`, attaching each row's source `:file`.

   Two-stage to fit the carto-search budget:
     1. Cheap qn-only enumeration via `cq/carto-search :locations? false`.
     2. Stat-only file resolution via `qn->file` (no source-parse).

   The previous `:locations? true` path triggered `snippet->location`
   per row, which parses each candidate file via `extract-form` —
   5000-row enumerations exhausted the carto-search budget and the
   whole detector silently returned `[]` (kanban 452ba1ac, 2026-05-04)."
  [scope project-dir]
  (rescue []
    (let [rows (cq/carto-search {:ns-pattern "" :code-only? true :scope scope :limit 5000
                                     :locations? false})]
          (mapv (fn [r] (assoc r :file (qn->file (:qn r) project-dir)))
                rows))))

(defn- collect-file->qn
  "First-qn-seen-per-file map. Used to synthesize :qn for the FILE-level
   detector row."
  [rows]
  (reduce (fn [acc {:keys [qn file]}]
            (if (and (string? file) (string? qn) (not (contains? acc file)))
              (assoc acc file qn)
              acc))
          {}
          rows))

(defn- collect-file-stats
  "Map `file -> {:churn n :loc m}` over the distinct file set of `rows`.
   Churn comes from ONE `git log` over `repo-root`, joined to the files;
   git/IO failures are absorbed inside the helpers (0 churn / 0 LOC)."
  [rows since-days repo-root]
  (let [files     (->> rows
                       (keep :file)
                       (filter string?)
                       distinct)
        churn-of  (churn-for-files files
                                   (git-churn-by-path since-days repo-root)
                                   repo-root)]
    (into {}
          (map (fn [path]
                 [path {:churn (get churn-of path 0)
                        :loc   (file-loc path)}]))
          files)))

;; =============================================================================
;; run-fn
;; =============================================================================

(defn- scope->repo-root
  "The root directory `scope` resolves to through the path anchor
   (`anchor/*anchor*`), the root the detect handler holds rows to, so every
   file this detector names lies under it. nil on miss."
  [scope]
  (when (string? scope)
    (rescue nil
      (let [path (anchor/-root anchor/*anchor* scope)]
        (when (and (string? path) (.isDirectory (io/file path)))
          path)))))

(defn- paths->repo-root
  "First entry of `paths` that resolves to an existing directory.
   Tolerates nil / non-string entries gracefully."
  [paths]
  (when (sequential? paths)
    (some (fn [p]
            (when (string? p)
              (let [f (io/file p)]
                (when (and (.exists f) (.isDirectory f))
                  (.getAbsolutePath f)))))
          paths)))

(defn- resolve-repo-root
  "Pick the most specific repo-root, in this order:
     1. explicit `:repo-root` param (trimmed, non-blank)
     2. first usable entry from `:paths`
     3. project-tree lookup on `:scope`
     4. JVM cwd (last-resort fallback)

   Default (4) is the bug we're fixing: when scope ≠ cwd, every
   `qn->file` lookup resolved to the wrong tree and returned nil."
  [scope repo-root paths]
  (or (when (string? repo-root) (not-empty (str/trim repo-root)))
      (paths->repo-root paths)
      (scope->repo-root scope)
      (System/getProperty "user.dir")))

(defn run-fn
  "Detector entry-point. See ns docstring for algorithm + scoring.

   `params` keys honored:
     :scope       (str, required)
     :since-days  (int, optional, default 90)
     :repo-root   (str, optional) — explicit override.
     :paths       (vec<str>, optional) — first existing-directory entry
                  wins when `:repo-root` is absent. Mirrors the carto
                  `:paths` convention used by sibling tools.

   Repo-root resolution order (see `resolve-repo-root`):
     1. explicit :repo-root
     2. first usable :paths entry
     3. project-tree lookup on :scope
     4. JVM cwd

   :limit/:min-confidence are applied post-hoc by the dispatcher."
  [{:keys [scope since-days repo-root paths]}]
  (let [scope' (when (string? scope) (not-empty (str/trim scope)))
        days   (cond (number? since-days) (long since-days)
                     (string? since-days) (parse-long (str/trim since-days))
                     :else                nil)
        since  (if (and days (pos? days)) days 90)
        root   (resolve-repo-root scope' repo-root paths)]
    (if-not scope'
      []
      (let [rows       (do (admission/check-cancelled!) (enumerate-rows scope' root))
            file->qn   (collect-file->qn rows)
            file-stats (do (admission/check-cancelled!) (collect-file-stats rows since root))]
        (rows->candidates file-stats file->qn {:since-days since})))))

;; =============================================================================
;; Registration (top-level side effect, per detector contract)
;; =============================================================================

(core/register!
 :churn
 {:name        "churn"
  :description (str "Rank files in scope by churn x LOC where churn = "
                    "number of git commits touching the file in the last "
                    "N days (default 90). FILE-grained: emits one row "
                    "per hotspot file with :qn=<ns>/__file__ sentinel. "
                    "Confidence saturates at score 5000 (hot + large).")
  :run-fn      #'run-fn
  :footprint   {:ns-pattern-honored? false
                :form-types          #{"defn" "def"}
                :relations           #{}
                :params-keys         #{:scope :since-days :repo-root :paths}}})