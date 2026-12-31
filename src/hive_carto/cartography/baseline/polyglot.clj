;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.baseline.polyglot
  "Scope baseline classification for the POLYGLOT tier — the sibling of
   `cartography.baseline`, which does the same job for Clojure.

   CPPB role:
     Collect → `collect-state` (one `query/query-stale` call, tier-scoped)
     Promote → `classify`      (pure: state-map → strategy descriptor)

   The descriptor drives `handlers.auto`'s polyglot leg exactly as the
   Clojure descriptor drives its Clojure leg.

   THE EXTENSION PROBLEM
   ---------------------
   The Clojure tier knows its own extensions statically. The polyglot tier
   cannot: the engine speaks 158 languages and carto does not hold that
   list. Guessing has two failure modes, and they are not symmetric —
   under-guessing misses a language, but OVER-guessing names an extension
   the engine ignores, which stays untracked forever, reads as `:added` on
   every pass, and means the scope never reaches `:warm-fresh`.

   So the warm path does not guess. It CALIBRATES: the extensions worth
   walking are exactly the extensions of the files the engine already
   indexed in this scope, read back off the tracked hash paths. Every
   member of that set is there because the engine demonstrably handled it.

   That is circular for a scope with no baseline yet, so the COLD path —
   and only the cold path — uses `bootstrap-exts`, a deliberately generous
   list answering one cheap question: does this repo plausibly contain
   non-Clojure source at all? A false positive there costs one scan, which
   then calibrates. A pure-Clojure repo answers no and never pays the
   engine call.

   Known gap: a cold mixed repo whose only foreign language is outside
   `bootstrap-exts` classifies `:none`. `scan-polyglot` on the scope indexes
   it and calibration takes over from there.

   SOURCE ROOTS ARE A CLOJURE-TIER CONTRACT
   ----------------------------------------
   `:carto :source-roots` is honoured by the Clojure tier and ignored here,
   ON PURPOSE. A Clojure qn is derived from a namespace, and a namespace from
   the file's path relative to a CLASSPATH root, so that tier cannot index
   outside its roots. A polyglot qn is derived from the path relative to the
   PROJECT DIR, and Go/Rust/TS code lives wherever its build says (`cmd/`,
   `internal/`, `crates/`), so restricting this tier to Clojure roots would
   index nothing. The polyglot universe is the project dir minus
   `ignored-dirs`, git-ignored files, and MEMBER projects (nested
   `.hive-project.edn`, `cartography.members`). So `:added-detection
   :roots-unresolved` on a non-Clojure scope is the Clojure tier honestly
   saying it has no roots there, never a statement about this tier."
  (:require [clojure.java.shell :as shell]
            [clojure.set :as set]
            [clojure.string :as str]
            [hive-carto.cartography.query :as query]
            [hive-carto.cartography.scan.tags :as tags]
            [hive-dsl.result :refer [rescue]]
            [malli.core :as m]
            [hive-carto.cartography.worktree :as wt]
            [hive-carto.cartography.members :as members]
            [hive-carto.cartography.scan.tier :as tier]
            [hive-carto.cartography.scan.discovery :as discovery]))

;; =============================================================================
;; Domain (pure)
;; =============================================================================

(def clojure-exts
  "Extensions the CLOJURE tier owns. Excluded from every polyglot walk so the
   two tiers never claim the same file.

   A PROJECTION of `tier/clojure-tier-exts`, which is the single definition.
   This was a second hand-maintained copy, and a second copy is how the tiers
   came to disagree: this set already listed cljs while the promoter — the
   layer that decides what is actually INDEXED — consulted nothing at all, so
   every ClojureScript form landed in the index twice."
  tier/clojure-tier-exts)

(def bootstrap-exts
  "Cold-start probe set: is this scope plausibly WRITTEN IN a non-Clojure
   language?

   Used ONLY when there is no polyglot baseline to calibrate from, and only to
   decide whether to call the engine once.

   Deliberately conservative, and asymmetrically so. Under-detecting costs one
   explicit `scan-polyglot` (or `auto :polyglot \"force\"`), after which
   `calibrated-exts` — which carries NO such exclusions — tracks whatever the
   engine indexed. Over-detecting costs an engine spawn on every `auto`
   forever, for every repository, and if the engine then indexes nothing the
   tier stays cold and pays again next time.

   So script and infrastructure extensions are OUT even though the engine can
   read several of them: `.sh`, `.sql`, `.tf` and friends are incidental in
   almost every repository, and one build script must not make a Clojure
   project look like a shell project. What remains are extensions a repo is
   implemented in."
  #{"go" "py" "rs" "ts" "tsx" "js" "jsx" "mjs" "cjs" "java" "kt" "kts"
    "rb" "php" "c" "h" "cc" "cpp" "hpp" "cs" "swift" "scala" "ex" "exs"
    "erl" "hs" "ml" "lua" "zig" "dart" "jl" "nim" "gleam"
    "pl" "pm" "vue" "svelte" "fs" "fsx"})

(def ignored-dirs
  "Directory names never walked. Build output, vendored trees and VCS
   metadata: the engine skips them too, so tracking them would manufacture
   permanent `:added` churn.

   `.claude` is here for a different reason: it holds `worktrees/`, and a git
   worktree is a FULL SECOND CHECKOUT of this same project. Walking it indexes
   every file twice under one project-id, and since a qualified name is the
   identity key and the last writer wins, the worktree copy SHADOWS the real
   one. Measured on ClojureWasm: a whole `compliance-corelib` worktree's
   conformance tree sat in the index as first-class forms
.

   This is the WALKER's half of that defect. The other half is a scan pointed
   AT a worktree, which no ignore list can see because the worktree is then the
   root; `config/resolve-scan-scope` re-anchors that case onto the main
   checkout."
  #{".git" ".hg" ".svn" "node_modules" "target" "dist" "build" "out"
    ".cpcache" ".shadow-cljs" ".clj-kondo" ".lsp" ".idea" ".vscode"
    ".claude"
    "vendor" ".venv" "venv" "__pycache__" ".gradle" ".next" ".nuxt"
    "coverage" ".pytest_cache" ".mypy_cache" ".terraform" ".cache"})

(defn path-ext
  "Absolute path -> bare lowercase extension, or nil when there is none.
   Pure."
  [path]
  (let [base (last (str/split (str path) #"[/\\]"))
        idx  (str/last-index-of (str base) ".")]
    (when (and idx (pos? idx) (< (inc idx) (count base)))
      (str/lower-case (subs base (inc idx))))))

(defn calibrated-exts
  "Tracked polyglot paths -> the extension set worth walking for additions.

   This is the calibration: every member is an extension the engine actually
   produced an indexed file for in THIS scope. Clojure extensions are removed
   defensively — a provider that also reports `.clj` must not pull those files
   into the polyglot tier, where a Clojure sync would then fight it. Pure."
  [tracked-paths]
  (into #{}
        (comp (keep path-ext) (remove clojure-exts))
        tracked-paths))

(defn git-ignored
  "The subset of absolute `paths` that git ignores under `scope-dir`.

   Returns #{} when git is unavailable, the scope is not a repository, or
   nothing is ignored — an unreadable ignore list must never prune a real
   file. `-z` NUL-delimits stdin and stdout so a path containing a newline
   cannot split into two. Exit 1 is git's `nothing matched`, not an error."
  [scope-dir paths]
  (rescue #{}
    (if (empty? paths)
      #{}
      (let [{:keys [exit out]} (shell/sh "git" "-C" (str scope-dir)
                                         "check-ignore" "-z" "--stdin"
                                         :in (str/join "\u0000" paths))]
        (if (zero? exit)
          (set (remove str/blank? (str/split out #"\u0000")))
          #{})))))

(defn walk-exts
  "Absolute `scope-dir` -> the set of files under it whose extension `exts`
   keeps, skipping `ignored-dirs` and anything outside the scope universe.
   `exts` is a set of extensions or a predicate over one. Returns nil (never
   `#{}`) when the walk could not run, because `query-stale` reads nil as
   `not computed` and an empty set as `nothing added`.

   The git-ignore pass is what keeps `ignored-dirs` honest: that set is a
   static list of directory NAMES, so a repo whose build output lives
   somewhere it does not name (`.zig-cache`, `zig-pkg`, a vendored worktree)
   contributes files the ENGINE never indexes. Those files can never be
   hashed, so they read as permanently `:added` and the scope never reaches
   `:warm-fresh`.

   A directory holding its own `.git` (a nested worktree or repository) is a
   BOUNDARY: it is not entered, and each walked file is admitted by the one
   universe predicate `discovery/scope-file?` over the git-ignored set and
   those boundaries, the same decision scan discovery and staleness make.

   A MEMBER directory — one declaring a project of its own in a nested
   `.hive-project.edn` (`members/member-dir?`) — is never entered. Its files
   belong to the member's scope, and walking them here made a workspace
   permanently stale whenever any sibling service moved, and offered every
   sibling's files to the barren-hash pass."
  [scope-dir exts]
  (when (and (string? scope-dir) (or (fn? exts) (seq exts)))
    (rescue nil
      (let [root (java.io.File. ^String scope-dir)]
        (when (.isDirectory root)
          (let [own (members/declared-id scope-dir)
                [walked boundaries]
                (loop [[^java.io.File d & more] [root]
                       acc #{} boundaries #{}]
                  (if (nil? d)
                    [acc boundaries]
                    (let [children (or (.listFiles d) (make-array java.io.File 0))
                          dirs (filterv (fn [^java.io.File f]
                                          (and (.isDirectory f)
                                               (not (contains? ignored-dirs (.getName f)))
                                               (not (members/member-dir? own (.getPath f)))))
                                        children)
                          nested (filterv #(.exists (java.io.File. ^java.io.File % ".git")) dirs)
                          descend (remove (set nested) dirs)
                          files (filter (fn [^java.io.File f]
                                          (and (.isFile f)
                                               (some-> (path-ext (.getName f)) exts)))
                                        children)]
                      (recur (concat more descend)
                             (into acc (map #(.getAbsolutePath ^java.io.File %) files))
                             (into boundaries (map #(.relativize (.toPath root) (.toPath ^java.io.File %)) nested))))))
                rel      (fn [^String f] (str (.relativize (.toPath root) (.toPath (java.io.File. f)))))
                excluded (into #{} (map rel) (git-ignored scope-dir walked))]
            (into #{} (filter #(discovery/scope-file? (rel %) excluded boundaries)) walked)))))))

(defn classify
  "Pure classification of polyglot scope state into a routing strategy.

   Input is `query/query-stale`'s shape plus `:scope` and `:probe` — the
   cold-path bootstrap walk result (a set, or nil for `not computed`).

   Output {:strategy :none|:cold|:warm-stale|:warm-fresh :baseline N
           :stale N :deleted N :scope str}

     :none        no baseline AND the probe found no foreign source — this
                  scope has nothing for the engine, so it is never called.
     :cold        no baseline, but foreign source is present (or the probe
                  could not run, which is not evidence of absence).
     :warm-stale  baseline present, ≥1 changed/added/deleted foreign file.
     :warm-fresh  baseline present, nothing changed."
  [{:keys [total-tracked stored-hashes stale-files changed-count scope probe]}]
  (let [tracked  (or total-tracked (count stored-hashes))
        stale    (or changed-count (count stale-files))
        deleted  (->> stale-files (filter #(= :deleted (:change %))) count)
        strategy (cond
                   (pos? tracked)             (if (pos? stale) :warm-stale :warm-fresh)
                   ;; nil probe = could not walk; absence of evidence is not
                   ;; evidence of absence, so fall through to a scan.
                   (and (some? probe)
                        (empty? probe))       :none
                   :else                      :cold)]
    {:strategy strategy
     :baseline tracked
     :stale    stale
     :deleted  deleted
     :scope    scope}))

;; =============================================================================
;; Collect (effectful leaf)
;; =============================================================================

(defn- restrict
  "The walked set restricted to `only-files` (absolute or root-relative), or
   the walked set itself when `only-files` is nil. nil stays nil: `could not
   walk` must survive the restriction."
  [scope-dir only-files walked]
  (when (some? walked)
    (if (nil? only-files)
      walked
      (set (wt/select-only scope-dir only-files walked)))))

(defn collect-state
  "Gather polyglot baseline state for a scope. `scope-dir` is the resolved
   absolute directory (the caller already has it; this leaf does not resolve
   scopes). The bootstrap probe runs ONLY when there is no baseline.

   `only-files`, when given, is the set of files this scope may index at all:
   a worktree's delta. Both the added-file walk and the cold probe are
   restricted to it, so a file the worktree did not touch is never `:added`
   here and never makes a delta-only worktree read as a cold Go project."
  [{:keys [scope scope-dir only-files]}]
  (let [stale (query/query-stale
               {:scope    scope
                :hash-tag tags/polyglot-hash-tag
                :walk-fn  (fn [_scope stored-paths]
                            (restrict scope-dir only-files
                                      (walk-exts scope-dir (calibrated-exts stored-paths))))})
        cold? (zero? (:total-tracked stale 0))]
    (assoc stale
           :scope scope
           :probe (when cold?
                    (restrict scope-dir only-files (walk-exts scope-dir bootstrap-exts))))))

(defn classify-scope
  "Collect → Promote. One IO call, then pure classification."
  [{:keys [scope scope-dir only-files]}]
  (classify (collect-state {:scope scope :scope-dir scope-dir :only-files only-files})))

;; =============================================================================
;; Contracts (malli)
;; =============================================================================

(def Strategy
  "Closed set — the boundary dispatches on it."
  [:enum :none :cold :warm-stale :warm-fresh])

(def Descriptor
  [:map
   [:strategy Strategy]
   [:baseline :int]
   [:stale :int]
   [:deleted :int]
   [:scope {:optional true} [:maybe :string]]])

(m/=> path-ext [:=> [:cat :any] [:maybe :string]])
(m/=> calibrated-exts [:=> [:cat [:maybe [:sequential :string]]] [:set :string]])
(m/=> walk-exts [:=> [:cat [:maybe :string] [:maybe [:or [:set :string] [:fn fn?]]]]
                 [:maybe [:set :string]]])
(m/=> classify [:=> [:cat :map] Descriptor])
(m/=> classify-scope [:=> [:cat :map] Descriptor])

(m/=> collect-state
      [:=> [:cat [:map [:scope {:optional true} [:maybe :string]]
                  [:scope-dir {:optional true} [:maybe :string]]]]
       [:map
        [:total-tracked :int]
        [:probe {:optional true} [:maybe [:set :string]]]]])
