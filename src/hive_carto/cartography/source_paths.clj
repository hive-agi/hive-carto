;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.source-paths
  "Keep a project's clojure-lsp `:source-paths` in sync with its deps.edn roots.

   Carto indexes whatever clojure-lsp returns, and clojure-lsp's coverage is
   governed by `:source-paths` in the project's `.lsp/config.edn`. To index
   `dev/`, `test/`, and any other deps.edn root (not just `src/`), this ns
   widens that config to the union of all deps.edn-declared, on-disk source
   roots — preserving any hand-written keys/comments (e.g. `:project-specs`).

   Grow-only + write-only-on-change → idempotent and safe to run on every scan."
  (:require [hive-shape.fs.ops :as file-ops]
            [hive-dsl.result :as r]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.string :as str]
            [rewrite-clj.zip :as z]
            [hive-carto.cartography.config :as config]
            [hive-shape.fs.roots :as shape-roots]))

(def ^:private default-project-specs
  "Mirrors the sidecar entrypoint else-branch (hive-mcp/docker/lsp-sidecar/
   analyze.sh): plain `clojure -Spath` classpath resolution with no aliases.

   A CREATED config MUST carry this. The moment a `.lsp/config.edn` exists the
   sidecar switches from the forced no-alias settings to `--settings {}`; a bare
   `{:source-paths …}` would let clojure-lsp fall back to default alias probing
   (the transitive-dep breakage that the else-branch avoids)."
  [{:project-path "deps.edn" :classpath-cmd ["clojure" "-Spath"]}])

(def ^:private clojure-build-files
  ["deps.edn" "project.clj" "bb.edn" "shadow-cljs.edn"])

(defn clojure-project?
  "True iff `project-dir` is an existing directory declaring a Clojure build
   (`deps.edn`, `project.clj`, `bb.edn` or `shadow-cljs.edn`). Never throws;
   nil and a non-directory are false."
  [project-dir]
  (boolean
   (when project-dir
     (let [^java.io.File dir (io/file (str project-dir))]
       (and (.isDirectory dir)
            (some (fn [marker]
                    (let [^java.io.File f (io/file dir ^String marker)]
                      (.isFile f)))
                  clojure-build-files))))))

(defn merge-source-paths
  "Pure: union `discovered` roots into `current`, returning a sorted-set of
   strings. Grow-only (never drops a `current` entry) and byte-stable (sorted
   rendering → no spurious config churn). Nil/empty inputs tolerated;
   non-string members dropped."
  [current discovered]
  (into (sorted-set)
        (filter string?)
        (concat current discovered)))

;; =============================================================================
;; Tracked-file guard — a scan must not dirty a repo it is only reading.
;;
;; `.lsp/config.edn` is a hand-written project file and IS TRACKED in some
;; repositories (clojure-lsp, hive-assay). Writing the widened `:source-paths`
;; into it left those checkouts dirty on every scan, which blocks a git
;; live fast-forward and forces the operator to revert before a hot reload
;;. Carto discovers the same roots in memory
;; from deps.edn / `:carto :source-roots` / the on-disk fallback, so the
;; on-disk widening is a convenience, never a requirement.
;;
;; Rule: write a config file that git TRACKS only when the caller passes
;; `:allow-tracked-write? true`. An UNTRACKED file (the usual case: `.lsp/` is
;; in many repos' .gitignore) is still created/widened on every scan exactly as
;; before — nothing that already worked changes.
;;
;; Pure decisions (`tracked-write-verdict`) + injectable probes so the rule is
;; unit-testable without git.
;; =============================================================================

(defn tracked-write-verdict
  "Pure: may a scan write `path` given what git reports about it?

   `tracked?`     — `path` is in the git index of the work-tree it lives in.
   `allow-tracked?` — the caller explicitly allowed writing a tracked file.

   Returns `{:write? true}` or `{:write? false :skipped :tracked-file}`."
  [tracked? allow-tracked?]
  (if (and tracked? (not allow-tracked?))
    {:write? false :skipped :tracked-file}
    {:write? true}))

(defn- git-tracked?
  "True when `path` is a TRACKED file in a git work-tree. False for a path
   outside any work-tree, a git-less directory, or any git failure — an
   unanswerable probe never blocks a write that used to happen."
  [path]
  (r/rescue false
    (let [dir (.getParent (io/file (str path)))
          {:keys [exit out]} (shell/sh "git" "-C" (str dir)
                                       "ls-files" "--error-unmatch"
                                       "--" (str path))]
      (and (zero? exit) (not (str/blank? (str out)))))))

(defn dump-stale?
  "Pure staleness decision for the sidecar analysis dump (kanban 20260629195812).

   `dump-ts-epoch-s`  — the dump's meta.edn :timestamp (epoch SECONDS), or nil
                        when no dump exists yet.
   `config-mtimes-ms` — lastModified (epoch MILLIS) of the config files that
                        govern LSP coverage (.lsp/config.edn, deps.edn);
                        callers pass only files that exist.

   Stale iff a governing config file is NEWER than the dump — including the
   no-dump-yet case. No config files ⇒ nothing can have widened ⇒ fresh."
  [dump-ts-epoch-s config-mtimes-ms]
  (boolean
   (and (seq config-mtimes-ms)
        (or (nil? dump-ts-epoch-s)
            (let [dump-ms (* 1000 (long dump-ts-epoch-s))]
              (boolean (some #(> (long %) dump-ms) config-mtimes-ms)))))))

(defn index-roots
  "The relative index roots `ensure-source-paths!` folds into the LSP config.

   `extra-paths?` true (the default posture, see `config/carto-extra-paths?`)
   is the whole `file-ops/resolve-index-roots` union: deps.edn `:paths` + every
   alias `:extra-paths` + existing `.lsp/config.edn` + HCR `:carto :source-roots`
   + the on-disk src/test/dev fallback. False is the production-code view: only
   deps.edn `:paths` and the roots the project declares itself through HCR
   `:carto :source-roots`, so the test/dev harness is not widened in. Both are
   filtered to on-disk dirs and minus the project's `:carto :ignore`."
  [project-dir extra-paths?]
  (let [ignore? (config/ignore-pred project-dir)]
    (if extra-paths?
      (file-ops/resolve-index-roots project-dir {:ignore? ignore?})
      (->> (concat (shape-roots/deps-edn->roots
                    (select-keys (shape-roots/read-deps-edn project-dir) [:paths]))
                   (shape-roots/carto-source-roots project-dir))
           (shape-roots/expand-roots project-dir)
           (remove ignore?)
           distinct
           vec))))

(defn- write-config!
  "Effect boundary: put `merged` into `cfg-file`, creating it (with
   `default-project-specs`) when absent. Returns the result map without the
   tracked-file decision, which its caller makes."
  [cfg-file exists? content merged]
  (if exists?
    (let [new-str (-> (z/of-string content)
                      (z/assoc :source-paths merged)
                      z/root-string)]
      (spit cfg-file new-str)
      {:changed? true :source-paths (set merged) :path (str cfg-file) :created? false})
    (do (io/make-parents cfg-file)
        (spit cfg-file (str (pr-str {:source-paths  merged
                                     :project-specs default-project-specs})
                            "\n"))
        {:changed? true :source-paths (set merged) :path (str cfg-file) :created? true})))

(defn- unchanged-answer
  "The answer for a config whose `:source-paths` already holds `merged`."
  [cfg-file merged]
  {:changed? false :source-paths (set merged) :path (str cfg-file) :created? false})

(defn- refused-answer
  "The answer for a write the tracked-file guard refused: `skipped` names the
   refusal, and `merged` is still reported for observability."
  [cfg-file merged skipped]
  {:changed?     false
   :created?     false
   :source-paths (set merged)
   :path         (str cfg-file)
   :skipped      skipped})

(defn- not-a-clojure-project
  "The answer for a `project-dir` that declares no Clojure build."
  [project-dir]
  {:changed?     false
   :created?     false
   :source-paths #{}
   :path         (when project-dir
                   (str (io/file (str project-dir) ".lsp" "config.edn")))
   :skipped      :no-clojure-build})

(defn ensure-source-paths!
  "Idempotently merge a project's carto index roots into
   `<project-dir>/.lsp/config.edn`'s `:source-paths`.

   - REFUSES the whole write — create and widen alike — for a `project-dir`
     that is not a `clojure-project?`, returning `:skipped :no-clojure-build`.
   - REFUSES the write when the config file is TRACKED by git, returning
     `:skipped :tracked-file` and leaving the file byte-identical — a scan
     must not dirty a repo it is only reading.
     Pass `:allow-tracked-write? true` in the opts map to write it anyway;
     a scan NEVER passes it. An untracked file is created/widened as before.
   - Roots come from `index-roots`: by default `file-ops/resolve-index-roots`
     (deps.edn `:paths` + every alias `:extra-paths` + existing
     `.lsp/config.edn` `:source-paths` + HCR `:carto :source-roots` + on-disk
     src/test/dev fallback), filtered to on-disk dirs and minus any root
     matching the project's `:carto :ignore`. A project that sets
     `:carto {:extra-paths? false}` in its `.hive-project.edn` gets only
     deps.edn `:paths` + its declared `:carto :source-roots`. The option stops
     further widening; the union stays grow-only, so roots already in the
     config are never dropped.
   - UNION into the existing `:source-paths` (grow-only — never drops a hand-set
     root), rendered as a sorted-set for byte-stable output. The current set is
     read via the shared `file-ops/lsp-source-paths`.
   - Writes back ONLY when the merged set differs from the current one.
   - Existing file: rewrite-clj round-trip preserves comments + `:project-specs`.
   - Absent file: created with `:source-paths` AND `default-project-specs`.

   Never throws. Returns
     {:changed? bool :source-paths #{str} :path str :created? bool}
   with an extra `:skipped` on refusal, or {:changed? false :error str} on failure."
  ([project-dir] (ensure-source-paths! project-dir {}))
  ([project-dir opts]
   (r/rescue-log "carto/ensure-source-paths"
     {:changed? false :error "ensure-source-paths! failed"}
     (if-not (clojure-project? project-dir)
       (not-a-clojure-project project-dir)
       (let [roots    (index-roots project-dir (config/carto-extra-paths? project-dir))
             cfg-file (io/file project-dir ".lsp" "config.edn")
             exists?  (.exists cfg-file)
             content  (when exists? (slurp cfg-file))
             current  (set (file-ops/lsp-source-paths project-dir))
             merged   (merge-source-paths current roots)]
         (if (and exists? (= merged current))
           (unchanged-answer cfg-file merged)
           (let [verdict (tracked-write-verdict (git-tracked? cfg-file)
                                                (:allow-tracked-write? opts))]
             (if (:write? verdict)
               (write-config! cfg-file exists? content merged)
               (refused-answer cfg-file merged (:skipped verdict))))))))))