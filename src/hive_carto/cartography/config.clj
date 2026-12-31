;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.config
  "Typed config resolution for the carto store.

   Single source of truth for backend selection, collection naming, and
   sentinel-file location. Defaults align with XDG layout under
   <user.home>/.config/hive-mcp/data/carto/.

   Resolution priority (highest → lowest):
     caller-overrides > hive-mcp config-file > env var > defconfig :default

   Pattern mirrors hive-ingestor.config: defconfig declares env knobs,
   the adapter `resolve-cartography-config` consults hive-mcp.config.core
   for runtime overrides via try-resolve so tests can inject a stub
   (overrides-fn (constantly {})) without dragging hive-mcp on the
   classpath.

   Env contract:
     CARTO_BACKEND        — preferred backend keyword (default: :qdrant)
     CARTO_COLLECTION     — collection name           (default: \"carto_snippets\")
     CARTO_SENTINEL_PATH  — sentinel.edn absolute path
     CARTO_STRICT         — strict-mode? bool         (default: true)"
  (:require [hive-carto.resolve :as lazy]
            [clojure.string :as str]
            [hive-di.core :refer [defconfig env]]
            [hive-dsl.result :as r]
            [hive-cache.config :as cache-config]
            [hive-carto.carto-editing.config :as ce-config]
            [hive-cache.mem-guard :as mem-guard]
            [hive-system.fs.core :as hfs]
            [hive-shape.parse.edn]
            [malli.core :as m]
            [hive-carto.cartography.scope :as carto-scope]
            [hive-carto.cartography.worktree :as wt]
            [hive-carto.cartography.worktree.locate :as wt-locate]
            [hive-carto.runtime.ports :as ports]
            [hive-carto.cartography.scope-path :as scope-path]
            [hive-carto.cartography.scope-rows :as scope-rows]
            [hive-carto.cartography.scope-roots :as scope-roots]))

(def ^:private default-sentinel-path
  (str (System/getProperty "user.home")
       "/.config/hive-mcp/data/carto/preferred-backend.edn"))

(def default-project-id
  "Default project-id for carto operations when no explicit scope is passed.
   Single source of truth for cartography handlers, scan, and catchup."
  "hive-knowledge")

(defn- infer-scope-from-path
  "`:project-id` of the nearest `.hive-project.edn` at or above `path`, or nil.

   Prefers a host-injected `:kg/infer-scope` when one is present so a host
   with a richer project registry stays authoritative — EXCEPT where a nearer
   `.hive-project.edn` declares its own project, which wins over the ancestor
   the host named. It must NOT need a host: with no answer here an
   absolute-path scope stays a PATH, and a scan then mints snippet ids and
   KG endpoints under a different identity key than the same scan produces
   with a host attached.

   Shares `carto-scope/prefer-nearer-declaration` with the read path so a scan
   writes under the identity a later read resolves."
  [path]
  (let [ported (r/guard Exception nil
                        (let [pid (ports/invoke-or :kg/infer-scope nil path)]
                          (when (and pid (not= pid "global") (not (str/blank? (str pid))))
                            pid)))]
    (carto-scope/prefer-nearer-declaration
     path ported (carto-scope/ancestor-project-id path))))

(defn- blank-scope? [s]
  (or (nil? s) (and (string? s) (str/blank? s))))

(defn resolve-scope-or-pwd
  "Resolve carto scope with HCR walk-up from pwd as the fallback.

   Order:
     1. Explicit `scope` arg (non-blank string) — the raw scope, with an
        absolute path respelled canonically (symlinks resolved,
        `scope-path/canonical-scope`). This is the pre-canonical
        LSP/project-root anchor; `resolve-scan-scope` canonicalizes it into
        the identity project-id used for UUID minting.
     2. The nearest `.hive-project.edn` at or above (System/getProperty \"user.dir\").
     3. `default-project-id`."
  [scope]
  (or (when-not (blank-scope? scope) (scope-path/canonical-scope scope))
      (let [pid (infer-scope-from-path (System/getProperty "user.dir"))]
        (when (and pid (not= pid "global") (not (blank-scope? pid)))
          pid))
      default-project-id))

(defn- declared-project-id
  "The project-id a path DECLARES through its nearest `.hive-project.edn`
   (host registry consulted), with no worktree mapping applied. nil when
   nothing at or above the path declares one."
  [path]
  (let [pid (infer-scope-from-path path)]
    (when (and pid (not= pid "global") (not (blank-scope? pid)))
      pid)))

(defn worktree-of-path
  "The `worktree/WorktreeScope` of the linked worktree containing `path`,
   when that worktree and its main checkout declare the SAME project; nil
   for a main checkout, a worktree of a different project, or a path outside
   any worktree. Filesystem only."
  [path]
  (wt/describe path {:project-id-fn declared-project-id}))

(defn owner-scope-of-file
  "The project-id the rows of the single file `file` are keyed under, for a
   caller that names `scope` (nil falls back to the cwd's project): the
   resolved scope, or, for a file inside a linked worktree of that same
   project, the worktree's own scope id (`scope-rows/owner-scope`)."
  [scope file]
  (scope-rows/owner-scope (resolve-scope-or-pwd scope) (some-> file str) worktree-of-path))

(defn canonical-project-id
  "Map a raw scope/project-id to the canonical identity key.

   - Short-name input (no leading `/`)  → pass-through. A worktree scope id
     (`<pid>@<branch>`) is a short name and passes through too.
   - Absolute-path input inside a LINKED WORKTREE of the project it declares
                                        → that worktree's own scope id,
     `worktree/scope-id`, so nothing a worktree path minted ever lands under
     the parent's key (the shadow defect).
   - Any other absolute-path input      → the `:project-id` of the nearest
     `.hive-project.edn` at or above it, else its canonical (symlink-free) path.

   The canonical identity key for carto snippet + KG-edge UUID minting.
   Threaded into scans via `resolve-scan-scope` so read and write agree, and
   mirrored by `scope/canonical` on the read side."
  [project-id]
  (if (and (string? project-id) (str/starts-with? project-id "/"))
    (let [path (scope-path/canonical-scope project-id)]
      (or (:scope-id (worktree-of-path path)) (declared-project-id path) path))
    project-id))

(defn- try-resolve-project-by-id []
  (r/guard Exception nil
           (requiring-resolve 'hive-mcp.project.tree/query-project-by-id)))

(defn- try-resolve-ensure-project-tree! []
  (r/guard Exception nil
           (requiring-resolve 'hive-carto.cartography.handlers.scope-expand/ensure-project-tree-fresh!)))

(defn- try-resolve-indexed-file-paths []
  (r/guard Exception nil
           (requiring-resolve 'hive-carto.cartography.query/indexed-file-paths)))

(declare reanchor-worktree-dir)

(defn- tree-project-dir
  "The project-tree's `path` for `project-id` as a project root, or nil.
   A linked worktree declaring the same id is re-anchored onto its main
   checkout (`reanchor-worktree-dir`); a path that is no longer a directory
   (a worktree removed by a land) is nil, so resolution falls through to the
   next step. A tree entry can name a worktree, since a tree scan rooted
   inside one records the worktree's manifest copy under the project's id."
  [project-id path]
  (when (and (string? path) (:ok (hfs/absolute-dir? path)))
    (reanchor-worktree-dir path project-id)))

(defn- index->project-dir
  "Project root DERIVED from the carto index: the nearest manifest above an
   already-indexed file of `project-id` that declares that id, re-anchored
   onto the main checkout when that manifest is a linked worktree's own copy
   (`reanchor-worktree-dir`). `indexed-paths` is (pid opts -> [abs path ...])
   or nil.

   The index stores ABSOLUTE paths, so a scope it has scanned has already told
   us where it lives — no second registry, and no layout convention assumed.
   Placed ahead of the project-tree refresh in `scope->project-dir` because it
   answers for projects the tree will never hold: anything outside the hive
   workspace root. Memoized per project-id and dropped on scan.

   Returns nil when the scope has no indexed file, or when no ancestor of that
   file declares the id — it refuses rather than offering a near miss."
  [project-id indexed-paths]
  (carto-scope/cached-project-dir
   project-id
   (fn []
     (when indexed-paths
       (some #(some-> (carto-scope/ancestor-dir-for-pid % project-id)
                      (reanchor-worktree-dir project-id))
             (r/rescue nil (indexed-paths project-id {:limit 8})))))))

(defn- tree-repaired-dir
  "Step 5 of `scope->project-dir`: the tree lookup retried after an HCR
   project-tree refresh, or nil. Inside a KG pass
   (`scope-roots/*tree-repair?*` false) the refresh is never run: a forced
   refresh walks the whole workspace, so the miss is counted and resolution
   falls through to the declared fallback (CWF-2, HIGH durability)."
  [ensure-tree! cwd by-id effective-pid]
  (when ensure-tree!
    (if scope-roots/*tree-repair?*
      (when (r/ok? (r/rescue nil (ensure-tree! cwd #(some? (by-id)) effective-pid)))
        (by-id))
      (do (scope-roots/note-miss!) nil))))

(defn- bare-pid?
  "True when `scope` is a plain project-id: a non-blank string with no `/`
   and no worktree `@`."
  [scope]
  (and (string? scope) (not (blank-scope? scope))
       (not (str/includes? scope "/"))
       (not (wt/worktree-scope-id? scope))))

(defn- pwd-root-of
  "The nearest manifest root above the current directory, when that
   checkout declares `effective-pid`, else nil. Only a bare project-id asks:
   an absolute path or a worktree scope id never means the pwd project."
  [effective-pid]
  (when (bare-pid? effective-pid)
    (let [cwd     (System/getProperty "user.dir")
          cwd-pid (carto-scope/ancestor-project-id cwd)]
      (when (= (str effective-pid) (str cwd-pid))
        (carto-scope/ancestor-project-dir cwd)))))

(defn scope->project-dir
  "Resolve an effective scope/project-id to its on-disk project root.

   Order:
     0. Worktree scope id: `<pid>@<branch>` resolves the PARENT's root by
        this same order, then the worktree of that root checked out on
        `<branch>` (`worktree.locate/locate-worktree`). Filesystem only.
     1. Absolute existing directory — used verbatim.
     2. Matching pwd project        — nearest manifest root (duplicate-id tie-break).
     3. Short-name project-id       — project-tree port lookup (DIP, lazy).
     4. The carto INDEX itself      — the manifest above an indexed file of this
        scope. Answers for every project the tree cannot hold, notably any
        checkout outside the hive workspace root.
     5. A scan's seeded root (`scope-roots/known-dir`), else the tree lookup RETRIED after an HCR project-tree refresh — a
        project-id the tree has not indexed yet resolves here rather than
        falling through to the guess. The refresh is breaker-gated per
        project-id by `handlers.scope-expand/ensure-project-tree-fresh!`;
        once it reports an error rail the retry is skipped and resolution
        falls through to 6.
     6. Fallback                    — <hive-root>/<project-id>. A GUESS, correct
        only for projects laid out by that convention.

   Filesystem checks go through hive-system.fs (no direct java.io). Single
   source of truth for both read (snippet->location) and write
   (resolve-fn-name-to-location*) form-resolution paths, and performs the same
   populate-and-retry step as `handlers.scope-expand/scope->dir`.

   The 2-arity takes the ports explicitly: `:project-by-id` (pid -> project
   entity or nil), `:indexed-paths` (pid opts -> [abs path ...]) and
   `:ensure-tree!` (start-dir pred repair-key -> Result); any may be nil. The
   1-arity resolves them from the host."
  ([effective-pid]
   (scope->project-dir effective-pid
                       {:project-by-id (try-resolve-project-by-id)
                        :indexed-paths (try-resolve-indexed-file-paths)
                        :ensure-tree!  (try-resolve-ensure-project-tree!)}))
  ([effective-pid {:keys [project-by-id indexed-paths ensure-tree!] :as ports}]
   (let [cwd   (System/getProperty "user.dir")
         by-id (fn []
                 (when project-by-id
                   (tree-project-dir effective-pid
                                     (:project/path (project-by-id effective-pid)))))]
     (or (when-let [{:keys [parent-id branch]} (wt/parse-scope-id effective-pid)]
           (when-let [main (scope->project-dir parent-id ports)]
             (wt-locate/locate-worktree main branch)))
         (when (and (string? effective-pid) (:ok (hfs/absolute-dir? effective-pid)))
           effective-pid)
         ;; Duplicate project IDs can exist across workspace forests. The host's
         ;; singular query has no ambiguity signal and may return an unrelated
         ;; sibling, so the matching project containing pwd is authoritative.
         (pwd-root-of effective-pid)
         (by-id)
         (index->project-dir effective-pid indexed-paths)
         (scope-roots/known-dir effective-pid) ; never above 2-4: see its doc
         (tree-repaired-dir ensure-tree! cwd by-id effective-pid)
         (str (ce-config/hive-root) "/" effective-pid)))))

(defn main-worktree-root
  "The MAIN checkout root when `dir` is a LINKED git worktree, else nil.

   A linked worktree's `.git` is a FILE holding
   `gitdir: <main>/.git/worktrees/<name>`, and that directory holds a
   `commondir` file pointing back at the main `.git`. Resolving it yields the
   main `.git`, whose parent is the main checkout root.

   Filesystem reads only -- this never shells out to git, so it still answers
   from a JVM that cannot spawn a process. nil on anything unexpected."
  [dir]
  (wt/main-root-of dir))

(defn- reanchor-worktree-dir
  "Re-anchor a BARE-PID scan whose directory resolved into a linked worktree
   onto the MAIN checkout.

   This is the cwd artefact: the server runs inside a worktree, the caller
   names the PROJECT (`hive-mcp`), and `scope->project-dir` answers the
   worktree because pwd is in it. The caller asked for the project, not for
   this worktree, so the scan goes to the main checkout. Without this the
   worktree's paths were written under the parent's key and shadowed the real
   files.

   A scope that NAMES the worktree -- its path, or its `<pid>@<branch>` id --
   never reaches here: `resolve-scan-scope` gives it its own identity instead.

   Only re-anchors when the main root declares the SAME project-id. A worktree
   whose main checkout belongs to a different project is left alone rather than
   silently retargeted."
  [dir pid]
  (or (r/rescue nil
        (when-let [main (main-worktree-root dir)]
          (when (= (str pid) (str (canonical-project-id main)))
            main)))
      dir))

(defn resolve-scan-scope
  "Resolve a raw scope input to the scan-scope value
   {:project-id <canonical pid> :project-dir <on-disk root> [:worktree WorktreeScope]}.

   `:project-id` is the SINGLE canonical identity key threaded into every
   carto identity mint during a scan — snippet ids (cartography.identity/canonical-id)
   and KG call-edge :from/:to endpoints + :kg-edge/scope. `:project-dir` is
   the on-disk root for LSP resolution. Single source of scope truth for
   scan-project! and scan-files!.

   WORKTREES. A scope that names a linked git worktree of the project it
   declares -- by absolute path, or by its `<pid>@<branch>` scope id -- answers
   the worktree's OWN identity key and root, plus `:worktree`, the
   `worktree/WorktreeScope` the scan reads its delta from. A bare project-id
   whose directory merely resolves INTO a worktree (pwd is in one) is
   re-anchored onto the main checkout instead: the caller named the project.
   Either way nothing minted from a worktree path lands under the parent's
   key, which is the shadow defect; and a worktree
   scan indexes only its delta, which is the rescan defect
."
  [scope]
  ;; `raw` is the pre-canonical LSP/project-root ANCHOR (may be an abs path);
  ;; `pid` is the canonical identity key for UUID minting. project-dir MUST be
  ;; derived from `raw` (not `pid`) so an abs-path scope keeps its
  ;; absolute-existing-dir fast path — canonicalizing first collapses it to a
  ;; short name and misroutes repos outside HIVE_ROOT. See
  ;; CARTO-SCAN-SCOPE-REGRESSION (regressed by d66080a).
  (let [raw (resolve-scope-or-pwd scope)
        pid (canonical-project-id raw)
        dir (scope->project-dir raw)
        w   (when (wt/worktree-scope-id? pid) (worktree-of-path dir))]
    (if (and w (= (:scope-id w) pid))
      {:project-id  pid
       :project-dir (:worktree-dir w)
       :worktree    w}
      {:project-id  pid
       :project-dir (reanchor-worktree-dir dir pid)})))

(defn worktree-of-scope
  "The `worktree/WorktreeScope` a scope NAMES, or nil. A `<pid>@<branch>`
   scope id resolves through its parent's root to the worktree checked out on
   `<branch>`; an absolute path resolves when it lies inside a linked worktree
   of the project it declares. A bare project-id names no worktree. Filesystem
   only."
  [scope]
  (when (and (string? scope) (not (blank-scope? scope)))
    (let [{:keys [parent-id branch]} (wt/parse-scope-id scope)]
      (cond
        parent-id
        (some-> (scope->project-dir parent-id)
                (wt-locate/locate-worktree branch)
                worktree-of-path)

        (str/starts-with? scope "/")
        (worktree-of-path scope)

        :else nil))))

(defn rebase-into-worktree
  "Answer a worktree-addressed request with the WORKTREE's copy of a file.

   `scope` names the worktree (path or scope id) and `file` is where the index
   located a form. A form the worktree did not touch answers from the PARENT's
   row, whose `file:` is the main checkout's path; the file is identical in
   both trees (it is not in the delta), so the worktree's copy at the same
   relative address is the one the caller meant. Returns `file` unchanged for
   a non-worktree scope, a file outside the main checkout, or a rebased path
   that does not exist on disk."
  [scope file]
  (or (r/rescue nil
        (when (string? file)
          (when-let [w (worktree-of-scope scope)]
            (let [moved (wt/rebase-path (:main-dir w) (:worktree-dir w) file)]
              (when (and (not= moved file) (:ok (hfs/file? moved)))
                moved)))))
      file))

(defn scope-write-root
  "The directory a mutation addressed under `scope` may write into, or nil
   when the scope bounds nothing on disk.

   A scope naming a linked worktree (its `<pid>@<branch>` id or a path inside
   it) answers the worktree root. Any other absolute path answers the root of
   the nearest `.hive-project.edn` at or above it, else the path itself. A
   path that does not exist answers itself: the project above a deleted
   checkout is another checkout. A bare project-id answers nil: it names a
   project, not a checkout, so it cannot tell two checkouts of that project
   apart. So does the id of a worktree that is gone, which
   `gone-worktree-refusal` refuses. Filesystem only."
  [scope]
  (r/rescue nil
    (when (and (string? scope) (not (blank-scope? scope)))
      (if-let [w (worktree-of-scope scope)]
        (:worktree-dir w)
        (when (str/starts-with? scope "/")
          (let [path (java.io.File. ^String scope)]
            (or (when (.exists path) (carto-scope/ancestor-project-dir scope))
                (.getCanonicalPath path))))))))

(defn rebase-into-scope-root
  "Answer a request addressed to an absolute-path scope with THAT checkout's
   copy of a file the index located in another checkout of the same project.

   Two checkouts declaring one project-id (a clone, or a worktree the index
   holds no own rows for) share rows, so a located `file:` may name the other
   checkout. When `file` lies outside `scope-write-root`, it is moved from the
   root of the checkout it lies in to the scope's root, provided both roots
   declare the same project-id and the moved file exists. `file` unchanged
   otherwise. Filesystem only."
  [scope file]
  (or (r/rescue nil
        (when (string? file)
          (when-let [root (scope-write-root scope)]
            (when-not (and (wt/under? root file)
                           (= (wt/nearest-worktree-root root)
                              (wt/nearest-worktree-root file)))
              (when-let [from (or (wt/nearest-worktree-root file)
                                  (carto-scope/ancestor-project-dir file))]
                (when (= (carto-scope/ancestor-project-id from)
                         (carto-scope/ancestor-project-id root))
                  (let [moved (wt/rebase-path from root file)]
                    (when (and (not= moved file) (:ok (hfs/file? moved)))
                      moved))))))))
      file))

(defn- missing-worktree
  "What is missing of the worktree of project `parent-id` on `branch`: the
   directory git still records for it, else the branch no worktree of the main
   checkout is on."
  [parent-id branch]
  (let [main (scope->project-dir parent-id)
        dir  (wt-locate/recorded-worktree-dir main branch)]
    (cond
      (nil? dir)
      (str "no worktree of " main " has branch " branch " checked out")

      (:ok (hfs/absolute-dir? dir))
      (str dir " exists, but declares another project, or another repository"
           " also has a worktree on branch " branch)

      :else
      (str "its directory " dir " does not exist"))))

(defn- missing-scope-checkout
  "What is missing of `scope`, when it names a checkout that is gone: \"scope
   <s> names a worktree that is not there: <missing-worktree>\", or \"scope <s>
   does not exist\" for an absolute path. nil for a live checkout and for a bare
   project-id (which names a project, not a checkout). Filesystem only."
  [scope]
  (cond
    (not (string? scope)) nil

    (str/starts-with? scope "/")
    (when-not (.exists (java.io.File. ^String scope))
      (str "scope " scope " does not exist"))

    :else
    (when-let [{:keys [parent-id branch]} (wt/parse-scope-id scope)]
      (when-not (worktree-of-scope scope)
        (str "scope " scope " names a worktree that is not there: "
             (missing-worktree parent-id branch))))))

(defn gone-worktree-refusal
  "The refusal of a write `op` under a worktree scope id (`<pid>@<branch>`)
   that resolves to no worktree, naming the scope and what is missing; nil for
   every other scope. The index answers such an id with the parent's rows, so
   its files are the main checkout's."
  [scope op]
  (when-not (and (string? scope) (str/starts-with? scope "/"))
    (when-let [{:keys [parent-id branch]} (wt/parse-scope-id scope)]
      (when-not (worktree-of-scope scope)
        (str op " refused (data-safety): scope " scope " names a worktree that is"
             " not there: " (missing-worktree parent-id branch)
             ". Nothing was written. Create the worktree again, or pass the"
             " scope of the checkout to write.")))))

(defn gone-scope-refusal
  "The refusal of a write `op` under a scope that names a checkout which is
   gone: the id of such a worktree (`gone-worktree-refusal`), or an absolute
   path that does not exist. A project manifest above a missing path declares
   another checkout, never the one the path named. nil otherwise."
  [scope op]
  (or (gone-worktree-refusal scope op)
      (when (and (string? scope)
                 (str/starts-with? scope "/")
                 (not (.exists (java.io.File. ^String scope))))
        (str op " refused (data-safety): scope " scope " does not exist."
             " Nothing was written. Pass the scope of the checkout to write."))))

(defn gone-scope-note
  "The note a READ under `scope` carries when `scope` names a checkout that is
   gone (a worktree scope id with no worktree, or an absolute path that does
   not exist): what is missing, WHICH checkout answered instead (the parent
   project's main checkout, when its root resolves to an existing directory),
   and that the answer's paths lie in that checkout, not in the one the scope
   named. nil for a scope that names a live checkout and for a bare project-id.
   Filesystem only."
  [scope]
  (when-let [detail (missing-scope-checkout scope)]
    (let [parent (some-> (wt/parse-scope-id scope) :parent-id)
          root   (when parent (scope->project-dir parent))
          main   (when (and root (:ok (hfs/absolute-dir? root))) root)]
      (str "READ ANSWERED FROM ANOTHER CHECKOUT: " detail ". "
           (if main
             (str "The index answered from the parent project's rows, whose"
                  " files are " main "'s: the paths in this answer are under "
                  main ", not in the checkout this scope named.")
             (str "The paths in this answer lie in whichever checkout the index"
                  " could still locate, not in the checkout this scope named."))
           " Writes under this scope are refused."))))

(defn- outside-checkout-refusal
  "The refusal of a write `op` to `file` when `scope` bounds a checkout
   (`scope-write-root`) the file does not lie in; nil otherwise."
  [scope file op]
  (when-let [root (scope-write-root scope)]
    (let [canonical (when (string? file)
                      (r/rescue file (.getCanonicalPath (java.io.File. ^String file))))]
      (when-not (and canonical
                     (wt/under? root canonical)
                     (= (wt/nearest-worktree-root root)
                        (wt/nearest-worktree-root canonical)))
        (let [own-id (when-not (wt/worktree-scope-id? scope)
                       (:scope-id (wt/describe root {:project-id-fn carto-scope/ancestor-project-id})))]
          (str op " refused (data-safety): scope " scope " is the checkout "
               root " but the resolved target " (pr-str file)
               " lies outside it. Nothing was written. Pass :file with this"
               " checkout's copy, or rescan it (`carto auto --directory "
               root "`)."
               (when own-id
                 (str " This checkout is a linked worktree: pass scope=\"" own-id
                      "\" (its own scope id), so the qn resolves in this checkout"
                      " instead of its main checkout's index."))))))))

(defn worktree-write-refusal
  "nil when a mutation of `file` may proceed under `scope`; a refusal string
   when `scope` is the id of a worktree that is gone (`gone-worktree-refusal`),
   or bounds a checkout (`scope-write-root`) and `file` does not lie in it.
   Lying in it means under the root AND in the same linked worktree as the
   root (none, for a main checkout), so a main-checkout scope never writes
   into a worktree nested under it either. A bare project-id never refuses.
   When the root is a linked worktree, the refusal names its own scope id, the
   scope under which qns resolve in that checkout. Filesystem only."
  [scope file op]
  (or (gone-worktree-refusal scope op)
      (outside-checkout-refusal scope file op)))

(defconfig CartoConfig
  :preferred-backend (env "CARTO_BACKEND"
                          :default :qdrant
                          :type    :keyword
                          :doc     "Preferred backend for the :carto slot. Sentinel pins actual choice across sessions.")
  :collection-name   (env "CARTO_COLLECTION"
                          :default "carto_snippets"
                          :type    :string
                          :doc     "Collection name in the chosen vector backend.")
  :sentinel-path     (env "CARTO_SENTINEL_PATH"
                          :default default-sentinel-path
                          :type    :string
                          :doc     "Absolute path to sentinel.edn — pins backend across restarts.")
  :strict-mode?      (env "CARTO_STRICT"
                          :default true
                          :type    :bool
                          :doc     "When true, sentinel mismatch fails fast; when false, warn-and-continue.")
  ;; --- Heap-pressure governance (mem-guard) + scan working-set bounds. ---
  ;; Defaults mirror hive-carto.cartography.mem-guard/default-watermarks.
  :heap-soft         (env "CARTO_HEAP_SOFT"
                          :default 0.80
                          :type    :double
                          :doc     "Heap-fraction soft watermark: throttle (force GC + yield) at/above this.")
  :heap-hard         (env "CARTO_HEAP_HARD"
                          :default 0.92
                          :type    :double
                          :doc     "Heap-fraction hard watermark: gracefully abort remaining scan batches at/above this.")
  :gc-overhead-frac  (env "CARTO_GC_OVERHEAD"
                          :default 0.50
                          :type    :double
                          :doc     "GC-thrash escalation: a window spending >= this fraction of wall time in GC bumps pressure one notch.")
  :file-batch-size   (env "CARTO_FILE_BATCH"
                          :default 64
                          :type    :int
                          :doc     "Files per embed batch in scan-project! — caps peak working-set heap.")
  :heap-wait-max-ms  (env "CARTO_HEAP_WAIT_MS"
                          :default 90000
                          :type    :int
                          :doc     "Max ms run-scopes! blocks waiting for heap to recover before a scope (then proceeds best-effort).")
  :reconcile-on-scan? (env "CARTO_RECONCILE"
                          :default true
                          :type    :bool
                          :doc     "When true, a COMPLETE scan retracts stale cartography edges (last-verified < scan-start) so deleted/renamed forms stop accumulating orphan edges. Safe: edge ids are deterministic, so any over-retraction self-heals on the next scan.")
  :snippet-query-concurrency (env "CARTO_SNIPPET_QUERY_CONCURRENCY"
                          :default 8
                          :type    :int
                          :doc     "Permits of the vector-store gate the KG pass's per-namespace callee snippet-id queries fan out behind (hive-weave bounded-pmap on virtual threads).")
  :search-scope-concurrency (env "CARTO_SEARCH_SCOPE_CONCURRENCY"
                          :default 8
                          :type    :int
                          :doc     "Scope searches one multi-search call runs at once (hive-weave bounded-pmap on virtual threads): what the vector store absorbs from one request.")
  :query-embed-concurrency (env "CARTO_QUERY_EMBED_CONCURRENCY"
                          :default 2
                          :type    :int
                          :doc     "Permits of the gate on the interactive query embedder (query-embed/vectors): query embeds in flight from this process.")
  :query-embed-timeout-ms (env "CARTO_QUERY_EMBED_TIMEOUT_MS"
                          :default 5000
                          :type    :int
                          :doc     "Deadline on one query embed (permit wait plus the provider call). Past it the call answers no vector and each store embeds its own query.")
  :kondo-permits     (env "CARTO_KONDO_PERMITS"
                          :default 0
                          :type    :int
                          :doc     "Process-wide permits of the kondo CPU gate every incremental analysis chunk runs behind, whatever the number of concurrent passes; 0 means cores/2.")
  :edn-max-bytes     (env "CARTO_EDN_MAX_BYTES"
                          :default 1000000
                          :type    :int
                          :doc     "Skip any .edn larger than this at carto discovery — guards the 26MB tracked data/kg-export.edn OOM.")
  ;; --- Elastic post-write: gates on the finite resources a pass touches. ---
  :post-write-kg-permits       (env "CARTO_PW_KG_PERMITS"
                                    :default 1
                                    :type    :int
                                    :doc     "KG re-projection writers admitted at once (datalevin has one writer).")
  :post-write-journal-permits  (env "CARTO_PW_JOURNAL_PERMITS"
                                    :default 1
                                    :type    :int
                                    :doc     "Journal transacts (owed-marker clear, settled outcome) admitted at once.")
  :post-write-index-permits    (env "CARTO_PW_INDEX_PERMITS"
                                    :default 0
                                    :type    :int
                                    :doc     "Index legs (kondo analysis + embed) admitted at once; 0 means the core count.")
  :post-write-gate-timeout-ms  (env "CARTO_PW_GATE_TIMEOUT_MS"
                                    :default 120000
                                    :type    :int
                                    :doc     "Longest wait for a post-write gate permit; past it the leg fails and its commit stays owed.")
  :post-write-group-ms         (env "CARTO_PW_GROUP_MS"
                                    :default 10
                                    :type    :int
                                    :doc     "Group-commit ceiling: how long the KG writer leader waits to batch other passes' KG legs.")
  :post-write-debounce-ms      (env "CARTO_PW_DEBOUNCE_MS"
                                    :default 50
                                    :type    :int
                                    :doc     "Per-file debounce: a burst of writes to one file within this window projects once."))

;; Was `(r/guard Exception ...)`, which lets NoClassDefFoundError through —
;; the optional-hive-mcp case this resolve exists to absorb.
(def ^:private try-resolve #'lazy/try-resolve)
(defn- not-blank [s] (when (and (some? s) (not (and (string? s) (= "" s)))) s))

(defn- hive-mcp-get-config [dotted-key]
  (when-let [get-val (try-resolve 'hive-mcp.config.core/get-config-value)]
    (not-blank (get-val dotted-key))))

(defn hive-mcp-overrides
  "Build overrides from hive-mcp config-file under :services.carto-store.*.
   Single seam where hive-mcp coupling enters carto. Tests inject (constantly {})."
  []
  (cond-> {}
    (hive-mcp-get-config "services.carto-store.preferred-backend")
    (assoc :preferred-backend (hive-mcp-get-config "services.carto-store.preferred-backend"))
    (hive-mcp-get-config "services.carto-store.collection-name")
    (assoc :collection-name (hive-mcp-get-config "services.carto-store.collection-name"))
    (hive-mcp-get-config "services.carto-store.sentinel-path")
    (assoc :sentinel-path (hive-mcp-get-config "services.carto-store.sentinel-path"))
    (some? (hive-mcp-get-config "services.carto-store.strict-mode?"))
    (assoc :strict-mode? (hive-mcp-get-config "services.carto-store.strict-mode?"))))

(defn tidy-on-write?
  "Whether a successful carto write should auto-run `tidy` on the written file.
   Reads services.carto.tidy-on-write? from the hive-mcp config file; default
   false (opt-in). A missing/blank key resolves to false."
  []
  (boolean (hive-mcp-get-config "services.carto.tidy-on-write?")))

(defn resolve-cartography-config
  "Resolve CartoConfig. Returns Result.

   Priority: caller-overrides > hive-mcp config-file > env > :default.

   Opts: :caller-overrides, :overrides-fn (default hive-mcp-overrides),
         :env-fn (default System/getenv).
   Type mismatch surfaces as :err (no nil-mask)."
  ([] (resolve-cartography-config {}))
  ([{:keys [caller-overrides overrides-fn env-fn]
     :or   {caller-overrides {} overrides-fn hive-mcp-overrides}}]
   (let [overrides     (merge (overrides-fn) caller-overrides)
         resolver-opts (cond-> {} env-fn (assoc :env-fn env-fn))]
     (resolve-CartoConfig overrides resolver-opts))))

;; =============================================================================
;; Heap / scan-bound accessors (mem-guard inputs)
;;
;; mem-guard stays threshold-injected and config-free; these accessors are the
;; single seam where scan.clj + handlers resolve the runtime knobs and pass
;; them in. Best-effort: a config-resolution error degrades to the
;; mem-guard/code defaults rather than throwing on the scan hot path.
;; =============================================================================

(defn- resolved-config
  "Best-effort resolved CartoConfig map, or {} when resolution errs."
  []
  (let [res (resolve-cartography-config)]
    (if (r/ok? res) (:ok res) {})))

(defn heap-watermarks
  "Resolve mem-guard watermarks (env/config over code defaults). Shape matches
   `mem-guard/default-watermarks`: {:soft :hard :gc-overhead-frac}."
  []
  (let [c (resolved-config)]
    {:soft             (or (:heap-soft c)        (:soft mem-guard/default-watermarks))
     :hard             (or (:heap-hard c)        (:hard mem-guard/default-watermarks))
     :gc-overhead-frac (or (:gc-overhead-frac c) (:gc-overhead-frac mem-guard/default-watermarks))}))

(defn file-batch-size
  "Files per embed batch in scan-project! (working-set heap cap)."
  []
  (or (:file-batch-size (resolved-config)) 64))

(defn post-write-sizes
  "Sizes of the elastic post-write pass, from config over code defaults:
   {:kg-permits :journal-permits :index-permits :gate-timeout-ms :group-ms
    :debounce-ms}. An index permit count of 0 (the default) is the core count."
  []
  (let [c     (resolved-config)
        cores (.availableProcessors (Runtime/getRuntime))
        pos   (fn [k dflt] (let [v (get c k)] (if (and (int? v) (pos? v)) v dflt)))
        nneg  (fn [k dflt] (let [v (get c k)] (if (and (int? v) (not (neg? v))) v dflt)))]
    {:kg-permits      (pos :post-write-kg-permits 1)
     :journal-permits (pos :post-write-journal-permits 1)
     :index-permits   (pos :post-write-index-permits (max 1 cores))
     :gate-timeout-ms (pos :post-write-gate-timeout-ms 120000)
     :group-ms        (nneg :post-write-group-ms 10)
     :debounce-ms     (nneg :post-write-debounce-ms 50)}))

(defn heap-wait-max-ms
  "Max ms run-scopes! blocks waiting for heap recovery before proceeding."
  []
  (or (:heap-wait-max-ms (resolved-config)) 90000))

(defn pos-int-setting
  "CartoConfig key `k` when it resolves to a positive integer, else `default`.
   For the search fan-out knobs (:search-scope-concurrency,
   :query-embed-concurrency, :query-embed-timeout-ms): a config that cannot
   be read never disables search, it falls back to the default."
  [k default]
  (let [n (get (resolved-config) k)]
    (if (pos-int? n) n default)))

(m/=> pos-int-setting [:=> [:cat :keyword pos-int?] pos-int?])

(defn reconcile-on-scan?
  "Whether a complete scan should mark-and-sweep stale cartography edges.
   Defaults true; `contains?` guard so an explicit `false` is honored."
  []
  (let [c (resolved-config)]
    (if (contains? c :reconcile-on-scan?)
      (boolean (:reconcile-on-scan? c))
      true)))

(defn edn-max-bytes
  "Max .edn size (bytes) carto discovery will index; larger files are skipped.
   Clamped to the parser char cap so the byte gate never admits a file the
   parser would refuse (degrade to the bare :edn-file node)."
  []
  (min (or (:edn-max-bytes (resolved-config)) 1000000)
       hive-shape.parse.edn/default-max-chars))

;; =============================================================================
;; Carto discovery ignore filter — .hive-project.edn :carto {:ignore [...]}
;;
;; HCR-merged (ancestor + child) glob/prefix patterns matched against a
;; project-relative POSIX path. Honored by scan discovery: EDN fs-walk AND the
;; clj/cljel file-ns handed to the parser pool, so a pattern ignores files/dirs
;; uniformly across dialects. Applies ON TOP OF git-ignore + the hard prunes.
;; =============================================================================

(defn carto-ignore-patterns
  "HCR-merged `:carto :ignore` pattern strings from the .hive-project.edn
   walk-up chain rooted at project-dir (ancestor + child). Deduped vec; [] on
   any error."
  [project-dir]
  (r/rescue []
    (->> (cache-config/walk-parent-chain project-dir)
         (mapcat #(get-in % [:carto :ignore]))
         (filter string?)
         distinct
         vec)))

(defn extra-paths-from-chain
  "Pure: the effective `:carto :extra-paths?` over a ROOT-FIRST seq of
   `.hive-project.edn` maps (child last, as `walk-parent-chain` returns it).
   The nearest descriptor that declares a boolean wins; non-boolean values are
   ignored. TRUE when none declares it, so an absent key never narrows a scan."
  [chain]
  (let [declared (->> chain
                      (keep #(get-in % [:carto :extra-paths?]))
                      (filter boolean?)
                      last)]
    (if (nil? declared) true declared)))

(defn carto-extra-paths?
  "Whether a scan of `project-dir` indexes deps.edn alias `:extra-paths`
   (test/dev harness roots) as well as `:paths`. HCR-merged from the
   `.hive-project.edn` `:carto :extra-paths?` walk-up chain (see
   `extra-paths-from-chain`). Defaults TRUE, which is the behaviour scans have
   always had; only an explicit `false` keeps the index to deps.edn `:paths`.
   Never throws; any error reads as the default."
  [project-dir]
  (r/rescue true
    (extra-paths-from-chain (cache-config/walk-parent-chain project-dir))))

(defn- ->ignore-matchers
  "PathMatchers for one pattern at four anchorings so a bare dir/file name, a
   path prefix, or an explicit glob all match a project-relative path."
  [pattern]
  (let [fs (java.nio.file.FileSystems/getDefault)]
    (keep (fn [g] (r/guard Exception nil (.getPathMatcher fs (str "glob:" g))))
          (distinct [pattern (str "**/" pattern) (str pattern "/**") (str "**/" pattern "/**")]))))

(defn ignore-pred
  "Build `(fn [rel-path] -> bool)` matching a project-relative POSIX path
   against the project's carto ignore patterns. `(constantly false)` when none.
   Never throws — a bad pattern or path degrades to not-ignored."
  [project-dir]
  (let [matcher-sets (mapv ->ignore-matchers (carto-ignore-patterns project-dir))]
    (if (empty? matcher-sets)
      (constantly false)
      (fn [rel-path]
        (r/rescue false
          (let [p (java.nio.file.Paths/get rel-path (into-array String []))]
            (boolean (some (fn [ms] (some #(.matches ^java.nio.file.PathMatcher % p) ms))
                           matcher-sets))))))))

(def vendored-edn-paths
  "Path fragments whose .edn is VENDORED — generated or third-party, never the
   user's data — and so is never an addressable carto form.

   Measured on scope `hive` before a fleet scan: of 51,098 indexed EDN forms,
   15,275 (30%) came from `.clj-kondo/imports/**/config.edn` — lint configs for
   malli, promesa, pedestal and friends. clj-kondo REGENERATES that directory
   from the classpath on every `--copy-configs`, so it is not even stable
   input, and nobody edits it through `edn-edit`. Indexing it buys nothing and
   costs store size, scan time and embedding space, multiplied across 19+
   scopes.

   `.clj-kondo/config.edn` itself is NOT here: that one is hand-written and is
   exactly the kind of file a caller wants to read and edit.

   These are NOT covered by git-ignore: `.clj-kondo/imports/` is commonly
   untracked-but-not-ignored, and `git check-ignore` only reports what an
   ignore rule matches."
  [".lsp/config.edn"
   ".clj-kondo/imports/"])

(defn vendored-edn?
  "True when `path` is a vendored .edn no caller addresses. Pure.

   ONE definition: the full-scan walk (`adapters/-list-edn-files`) and the
   incremental path (`discovery/discover-edn`) both project through it, so a
   file cannot be skipped by one and indexed by the other — which is how a
   node flip-flops between an incremental rescan and a full scan."
  [^String path]
  (boolean
   (when (string? path)
     (some (fn [^String frag]
             (if (str/ends-with? frag "/")
               (str/includes? path (str "/" frag))
               (str/ends-with? path (str "/" frag))))
           vendored-edn-paths))))

(defn project-rel-path
  "Project-relative POSIX path of `abs` under `project-dir`, or `abs` unchanged
   when it is not under project-dir."
  [project-dir abs]
  (let [pd (str project-dir) a (str abs)]
    (if (str/starts-with? a (str pd "/")) (subs a (inc (count pd))) a)))

(defn subdir-scope-path
  "Absolute path a carto query scoped to `scope` must post-filter its hits by,
   or nil when no narrowing applies.

   The carto index is bucketed per canonical project-id, so a query scoped to a
   directory NESTED below a project root answers from the WHOLE project bucket.
   Returns the canonical absolute subdir path when `scope` (a) is an absolute
   path that resolves to a real project (`canonical-project-id` maps it to a
   short-name) and (b) sits strictly below that project's root. Returns nil for
   short-name scopes, project roots, and absolute paths under no manifest."
  [scope]
  (when (and (string? scope)
             (str/starts-with? scope "/")
             ;; canonical-project-id maps an under-a-project abs path to a
             ;; short-name; an abs path under no manifest passes through equal.
             (not= (canonical-project-id scope) scope))
    (let [root (carto-scope/ancestor-project-dir scope)]
      (when (and root
                 (not (str/blank? (str root)))
                 ;; strict subdir: project-rel-path yields a RELATIVE path, i.e.
                 ;; it differs from the untouched absolute `scope`.
                 (not= (project-rel-path root scope) scope))
        (r/rescue scope (.getCanonicalPath (java.io.File. ^String scope)))))))

(defn filter-hits-to-subdir
  "Narrow carto search `hits` to a nested `scope`.

   When `scope` names a directory nested below its project root, returns only
   the hits whose `:file` lives under that subdir; otherwise returns `hits`
   unchanged (as a vector). Without this a subdir scope leaks hits from the
   whole parent project-id bucket."
  [scope hits]
  (if-let [subdir (subdir-scope-path scope)]
    (let [pfx (str subdir "/")]
      (filterv (fn [h] (let [f (:file h)]
                         (and (string? f) (str/starts-with? f pfx))))
               hits))
    (vec hits)))

(def RawScope
  "Raw carto scope input: project-id short-name or absolute path; nil/blank means unset."
  [:maybe :string])

(def ProjectId
  "Resolved effective scope: non-blank project-id or absolute-path anchor."
  [:and :string [:fn #(not (str/blank? %))]])

(m/=> resolve-scope-or-pwd [:=> [:cat RawScope] ProjectId])

(m/=> owner-scope-of-file [:=> [:cat RawScope [:maybe :any]] ProjectId])

(def ScopeInput
  "A scope as callers pass it: a short project-id, a worktree scope id
   (`<pid>@<branch>`), an absolute path, or nothing."
  [:or :nil
   [:enum "hive-carto" "hive-mcp" "hive-carto@main" "/tmp" "/" "/home" "/nonexistent/x/y" ""]
   :string])

(def AbsPath
  "An absolute filesystem path."
  [:and {:gen/elements ["/tmp" "/" "/home" "/nonexistent/a/b.clj" "/tmp/x.edn"]}
   :string [:fn #(clojure.string/starts-with? % "/")]])

(def MaybeFile
  "A located file as the index answers it: an absolute path, or absent."
  [:or :nil AbsPath :string])

(def WorktreeScope
  "The `worktree/WorktreeScope` a linked worktree describes."
  [:map
   [:parent-id :string] [:scope-id :string] [:branch :string]
   [:main-dir :string] [:worktree-dir :string]])

(def ScanScope
  "What `resolve-scan-scope` answers."
  [:map
   [:project-id ProjectId]
   [:project-dir :string]
   [:worktree {:optional true} WorktreeScope]])

(def Hit
  "A carto search hit, as far as subdir filtering reads it."
  [:map [:file {:optional true} [:maybe :string]]])

(def ConfigChain
  "Root-first `.hive-project.edn` maps, child last."
  [:sequential [:map [:carto {:optional true}
                      [:map [:extra-paths? {:optional true} [:or :boolean :string :nil]]]]]])

(m/=> worktree-of-path [:=> [:cat [:maybe :string]] [:maybe WorktreeScope]])
(m/=> canonical-project-id [:=> [:cat ScopeInput] ScopeInput])
(m/=> scope->project-dir [:=> [:cat [:string {:min 1}]] :string])
(m/=> main-worktree-root [:=> [:cat [:maybe :string]] [:maybe :string]])
(m/=> resolve-scan-scope [:=> [:cat ScopeInput] ScanScope])
(m/=> worktree-of-scope [:=> [:cat ScopeInput] [:maybe WorktreeScope]])
(m/=> rebase-into-worktree [:=> [:cat ScopeInput MaybeFile] MaybeFile])
(m/=> scope-write-root [:=> [:cat ScopeInput] [:maybe :string]])
(m/=> rebase-into-scope-root [:=> [:cat ScopeInput MaybeFile] MaybeFile])
(m/=> worktree-write-refusal [:=> [:cat ScopeInput MaybeFile :string] [:maybe :string]])
(m/=> hive-mcp-overrides [:=> [:cat] [:map
                                     [:preferred-backend {:optional true} :any]
                                     [:collection-name {:optional true} :any]
                                     [:sentinel-path {:optional true} :any]
                                     [:strict-mode? {:optional true} :any]]])
(m/=> tidy-on-write? [:=> [:cat] :boolean])
(m/=> resolve-cartography-config
      [:function
       [:=> [:cat] [:or [:map [:ok :map]] [:map [:error :any]]]]
       [:=> [:cat [:map
                   [:caller-overrides {:optional true} [:map-of :keyword :any]]
                   [:overrides-fn {:optional true} [:=> [:cat] [:map-of :keyword :any]]]
                   [:env-fn {:optional true} [:=> [:cat :string] [:maybe :string]]]]]
        [:or [:map [:ok :map]] [:map [:error :any]]]]])
(m/=> heap-watermarks [:=> [:cat] [:map {:closed true}
                                  [:soft number?] [:hard number?] [:gc-overhead-frac number?]]])
(m/=> file-batch-size [:=> [:cat] pos-int?])
(m/=> heap-wait-max-ms [:=> [:cat] nat-int?])
(m/=> reconcile-on-scan? [:=> [:cat] :boolean])
(m/=> edn-max-bytes [:=> [:cat] nat-int?])
(m/=> carto-ignore-patterns [:=> [:cat [:maybe :string]] [:vector :string]])
(m/=> extra-paths-from-chain [:=> [:cat ConfigChain] :boolean])
(m/=> carto-extra-paths? [:=> [:cat [:maybe :string]] :boolean])
(m/=> ignore-pred [:=> [:cat [:maybe :string]] [:=> [:cat :string] :boolean]])
(m/=> vendored-edn? [:=> [:cat [:or :nil :string
                                [:enum "/r/.lsp/config.edn" "/r/.clj-kondo/imports/malli/config.edn"
                                 "/r/.clj-kondo/config.edn" "/r/deps.edn"]]]
                     :boolean])
(m/=> project-rel-path [:=> [:cat [:or :string AbsPath] [:or :string AbsPath]] :string])
(m/=> subdir-scope-path [:=> [:cat ScopeInput] [:maybe :string]])
(m/=> filter-hits-to-subdir [:=> [:cat ScopeInput [:sequential Hit]] [:vector Hit]])

(m/=> gone-worktree-refusal [:=> [:cat ScopeInput :string] [:maybe :string]])

(m/=> gone-scope-refusal [:=> [:cat ScopeInput :string] [:maybe :string]])
