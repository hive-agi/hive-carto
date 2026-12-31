(ns hive-carto.cartography.handlers.scope-expand
  (:require [hive-carto.cartography.handlers.common :refer [try-resolve]]
            [hive-dsl.result :as r]
            [hive-shape.fs.roots :as roots]
            [hive-spi.log.ports :as log]
            [malli.core :as m]
            [hive-carto.cartography.scope-roots :as scope-roots]))

(declare query-project-dir find-workspace-ancestor ensure-project-tree-fresh! ensure-project-tree-fresh* repair-deferred scope->dir read-hive-project-edn container-scope-config? workspace-scope? clj-build-files clojure-scope? clojure-descendant? descendant-scopes-for expand-workspace-scope)

(def ^:dynamic *project-tree-resolver*
  "Port to the host project tree: sym -> fn or nil. Defaults to `try-resolve`,
   which reaches `hive-mcp.project.tree/*` when the host is on the classpath.

   That tree is GLOBAL, process-wide state: `scan-project-tree!` resets its
   cache, registers every project config it walks, and persists entities to
   DataScript. A unit test that drives the fan-out on a temp workspace must
   bind this to a resolver that answers nil (or a stub), or it replaces the
   real tree with its fixture for every later caller in the JVM."
  try-resolve)

(defn- project-tree-fn
  "Resolve one `hive-mcp.project.tree` var through `*project-tree-resolver*`."
  [sym]
  (*project-tree-resolver* sym))

(def container-scope-types
  "Declared scope kinds that hold CHILD PROJECTS rather than code.

   Two vocabularies name the one fact across the ecosystem: `:type :workspace`
   (agora, hive, general) and `:project-type :umbrella` (captioning,
   tlearning), the latter being what `hive-mcp.project.tree/config->entity`
   reads. Both spellings mean the same thing to a scan: descend."
  #{:workspace :umbrella})

(defn container-scope-config?
  "True when a parsed `.hive-project.edn` declares a container scope, in
   EITHER vocabulary. The single reader of that fact — `workspace-scope?` and
   `find-workspace-ancestor` both project off it, so a new spelling is
   admitted once, here, and never by adding a second key to every project
   file."
  [config]
  (boolean (some container-scope-types [(:type config) (:project-type config)])))

(defn query-project-dir
  "Late-bound project-id -> File via the project-tree interface. Returns
   nil on miss (empty index, unknown id, or backend not loaded)."
  ^java.io.File [scope]
  (when-let [q (project-tree-fn 'hive-mcp.project.tree/query-project-by-id)]
    (r/rescue nil
              (when-let [path (:project/path (q scope))]
                (let [f (java.io.File. ^String path)]
                  (when (.isDirectory f) f))))))

(defn find-workspace-ancestor
  "Walk up from `start-dir` looking for a `.hive-project.edn` that declares a
   CONTAINER scope (`container-scope-config?`). Returns the abs path of the
   highest such ancestor, or nil. Stops at `user.home`.

   Without this, `maybe-scan-project-tree!` invoked from `user.dir`
   (typically a child project like hive-mcp) only discovers that
   subtree — the parent workspace stays invisible, so project-ids
   above the cwd never resolve."
  ^String [^String start-dir]
  (let [home (some-> (System/getProperty "user.home")
                     java.io.File.
                     .getAbsoluteFile)]
    (loop [^java.io.File dir (some-> start-dir java.io.File. .getAbsoluteFile)
           best nil]
      (cond
        (or (nil? dir) (= dir home))
        best

        :else
        (let [ws? (container-scope-config? (read-hive-project-edn dir))]
          (recur (.getParentFile dir)
                 (if ws? (.getAbsolutePath dir) best)))))))

(def ^:private max-repair-attempts
  "Forced rescans allowed per repair key before the breaker opens."
  3)

(def ^:private repair-cooldown-ms
  "Minimum interval between forced rescans for one repair key."
  60000)

(defonce ^:private repair-ledger
  ;; repair-key -> {:attempts long :last-ms long}
  (atom {}))

(defn reset-repair-ledger!
  "Clear the forced-rescan breaker, wholesale or for one repair key.
   Returns the ledger as it was before the clear."
  ([] (first (reset-vals! repair-ledger {})))
  ([repair-key] (first (swap-vals! repair-ledger dissoc repair-key))))

(defn repair-ledger-snapshot
  "Current breaker state: repair-key -> {:attempts n :last-ms t}."
  []
  @repair-ledger)

(def ^:private global-rescan-cooldown-ms
  "Minimum interval between ANY two forced rescans, whatever their repair key.
   A forced rescan walks the whole workspace (200 projects, a DataScript
   persist, a WARN per shadowed checkout), so the per-key breaker alone let
   every NEW unresolvable id buy its own scan: a ling wave brought a burst of
   them."
  120000)

(def ^:private idle-rescan-gate
  {:in-flight? false :last-ms nil})

(defonce ^:private rescan-gate
  ;; Process-wide single-flight + cooldown for forced rescans, ACROSS repair
  ;; keys. {:in-flight? bool :last-ms (epoch ms the last scan ended) | nil}
  (atom idle-rescan-gate))

(def RescanGate
  "The process-wide forced-rescan gate."
  [:map [:in-flight? :boolean] [:last-ms [:maybe :int]]])

(defn reset-rescan-gate!
  "Clear the process-wide forced-rescan gate (in-flight flag and cooldown).
   Returns the gate as it was before the clear."
  []
  (first (reset-vals! rescan-gate idle-rescan-gate)))

(m/=> reset-rescan-gate! [:=> [:cat] RescanGate])

(defn rescan-gate-snapshot
  "Current process-wide forced-rescan gate: {:in-flight? bool :last-ms t|nil}."
  []
  @rescan-gate)

(m/=> rescan-gate-snapshot [:=> [:cat] RescanGate])

(defn- repair-refusal
  "The per-key breaker's verdict for `repair-key` in `ledger`: nil when a
   forced rescan may be attempted, else the err Result that refuses it."
  [ledger repair-key now-ms]
  (let [{:keys [attempts last-ms] :or {attempts 0}} (get ledger repair-key)
        waited (when last-ms (- now-ms last-ms))]
    (cond
      (>= attempts max-repair-attempts)
      (r/err :project-tree/repair-abandoned
             {:repair-key repair-key :attempts attempts})

      (and waited (< waited repair-cooldown-ms))
      (r/err :project-tree/repair-cooling
             {:repair-key repair-key
              :attempts attempts
              :retry-in-ms (- repair-cooldown-ms waited)}))))

(defn- claim-repair!
  "Atomically claim one forced-rescan attempt for `repair-key`.

   Returns (r/ok {:attempt n}) when the caller may scan, otherwise an err
   Result: :project-tree/repair-abandoned once `max-repair-attempts`
   consecutive attempts have failed, or :project-tree/repair-cooling while
   the previous attempt is still inside `repair-cooldown-ms`."
  [repair-key now-ms]
  (loop []
    (let [ledger @repair-ledger]
      (or (repair-refusal ledger repair-key now-ms)
          (let [attempts (get-in ledger [repair-key :attempts] 0)]
            (if (compare-and-set! repair-ledger ledger
                                  (assoc ledger repair-key
                                         {:attempts (inc attempts) :last-ms now-ms}))
              (r/ok {:attempt (inc attempts)})
              (recur)))))))

(defn- claim-rescan-slot!
  "Atomically claim the process-wide forced-rescan slot, whatever the repair
   key. Ok when no forced scan is in flight and the last one ended at least
   `global-rescan-cooldown-ms` ago; the caller then OWNS the slot and must
   `release-rescan-slot!`. Otherwise :project-tree/repair-cooling with
   :reason :scan-in-flight or :global-cooldown, and no scan is performed:
   a caller that arrives during a scan does not wait for it either."
  [repair-key now-ms]
  (loop []
    (let [{:keys [in-flight? last-ms] :as gate} @rescan-gate
          waited (when last-ms (- now-ms last-ms))]
      (cond
        in-flight?
        (r/err :project-tree/repair-cooling
               {:repair-key repair-key :reason :scan-in-flight
                :retry-in-ms global-rescan-cooldown-ms})

        (and waited (< waited global-rescan-cooldown-ms))
        (r/err :project-tree/repair-cooling
               {:repair-key repair-key :reason :global-cooldown
                :retry-in-ms (- global-rescan-cooldown-ms waited)})

        (compare-and-set! rescan-gate gate (assoc gate :in-flight? true))
        (r/ok {:slot :claimed})

        :else (recur)))))

(defn- release-rescan-slot!
  "Release the forced-rescan slot. `ended-ms` starts the global cooldown;
   nil releases without starting it (no scan was run)."
  [ended-ms]
  (swap! rescan-gate (fn [{:keys [last-ms]}]
                       {:in-flight? false :last-ms (or ended-ms last-ms)})))

(defn- forced-rescan!
  "Run ONE forced `scan!` of `root` under both breakers: the per-key ledger
   (`claim-repair!`) and the process-wide single-flight + cooldown
   (`claim-rescan-slot!`). The per-key verdict is read first, so a key whose
   own breaker is open never takes the global slot. Returns the claim Result
   on refusal, else (r/ok {:attempt n}) after the scan has run."
  [scan! root repair-key]
  (let [now-ms (System/currentTimeMillis)]
    (or (repair-refusal @repair-ledger repair-key now-ms)
        (let [slot (claim-rescan-slot! repair-key now-ms)]
          (if-not (r/ok? slot)
            slot
            (let [claim (claim-repair! repair-key now-ms)]
              (if-not (r/ok? claim)
                (do (release-rescan-slot! nil) claim)
                (try
                  (r/rescue nil (scan! root {:max-depth 5}))
                  claim
                  (finally
                    (release-rescan-slot! (System/currentTimeMillis)))))))))))

(defn ensure-project-tree-fresh!
  "Populate the project index through the HCR-aware project-tree entry
   points when carto cannot resolve a project-id. Carto stays at the
   late-bound interface boundary — no DataScript / Datahike imports leak
   into this namespace; only public entry points are called.

   `start-dir` is typically `user.dir`. The HCR root is the highest
   workspace ancestor of `start-dir`, falling back to `start-dir`.
   `predicate` phrases the freshness question as the resolution the
   caller actually needs (typically: did `query-project-by-id` succeed).
   `repair-key` scopes the per-key breaker; it defaults to `start-dir` and
   should be the project-id being resolved.

   Order: `maybe-scan-project-tree!` (a no-op while the tree is fresh),
   then — only if `predicate` is still false and BOTH breakers permit it —
   a forced `scan-project-tree!`. The breakers are the per-key ledger
   (`claim-repair!`) and a process-wide single-flight + cooldown ACROSS
   keys (`claim-rescan-slot!`): at most one forced scan in flight, and none
   within `global-rescan-cooldown-ms` of the last, however many distinct
   unresolvable ids arrive.

   Returns a Result. Ok rail: {:ok :fresh} or {:ok :rescanned}, and the
   breaker entry for `repair-key` is cleared. Error rail:
   :project-tree/unresolved (the forced scan ran, `predicate` still false),
   :project-tree/repair-abandoned or :project-tree/repair-cooling (no scan
   performed — see `claim-repair!` and `claim-rescan-slot!`),
   :project-tree/scan-unavailable, or :project-tree/backend-unavailable when
   project-tree is not on the classpath. A forced scan walks the whole
   workspace, so an error rail is an answer to be accepted, never a reason
   to call again in a loop."
  ([^String start-dir predicate]
   (ensure-project-tree-fresh! start-dir predicate start-dir))
  ([^String start-dir predicate repair-key]
   (if-not scope-roots/*tree-repair?*
     (repair-deferred repair-key)
     (ensure-project-tree-fresh* start-dir predicate repair-key))))

(defn- repair-deferred
  "The declared outcome of a project-tree repair asked for inside a KG pass
   (`scope-roots/*tree-repair?*` false): no scan, the miss counted."
  [repair-key]
  (scope-roots/note-miss!)
  (r/err :project-tree/repair-deferred {:repair-key repair-key}))

(defn- ensure-project-tree-fresh*
  [^String start-dir predicate repair-key]
  (if-let [maybe-scan! (project-tree-fn 'hive-mcp.project.tree/maybe-scan-project-tree!)]
    (let [root (or (find-workspace-ancestor start-dir) start-dir)]
      (r/rescue nil (maybe-scan! root))
      (if (predicate)
        (do (reset-repair-ledger! repair-key)
            (r/ok :fresh))
        (if-let [scan! (project-tree-fn 'hive-mcp.project.tree/scan-project-tree!)]
          (let [claim (forced-rescan! scan! root repair-key)]
            (cond
              (not (r/ok? claim))
              claim

              (predicate)
              (do (reset-repair-ledger! repair-key)
                  (r/ok :rescanned))

              :else
              (do (log/debug "Forced project-tree rescan did not resolve"
                             {:repair-key repair-key :root root
                              :attempt (get-in claim [:ok :attempt])})
                  (r/err :project-tree/unresolved
                         {:repair-key repair-key :root root
                          :attempt (get-in claim [:ok :attempt])}))))
          (r/err :project-tree/scan-unavailable {:repair-key repair-key}))))
    (r/err :project-tree/backend-unavailable {:start-dir start-dir})))

(defn scope->dir
  "Resolve scope -> abs dir File. Accepts: abs path string OR project-id.

   Project-id resolution goes through the late-bound project-tree
   interface (`query-project-by-id`). On miss — typical after a fresh
   JVM where the index hasn't been populated — attempts one breaker-gated
   repair via `ensure-project-tree-fresh!` and retries once. Returns nil
   when the repair is refused or does not resolve. Carto never touches
   the underlying index backend (DataScript today, Datahike tomorrow)
   directly."
  ^java.io.File [scope]
  (when (string? scope)
    (or (let [f (java.io.File. ^String scope)]
          (when (and (.isAbsolute f) (.exists f) (.isDirectory f)) f))
        (query-project-dir scope)
        (when (r/ok? (ensure-project-tree-fresh!
                      (System/getProperty "user.dir")
                      #(some? (query-project-dir scope))
                      scope))
          (query-project-dir scope)))))

(defn read-hive-project-edn
  "The `.hive-project.edn` at dir as a map, or nil (missing, malformed or
   not a map), through `hive-shape.fs.roots/read-manifest`."
  [^java.io.File dir]
  (when dir
    (roots/read-manifest (.getPath dir) ".hive-project.edn")))

(defn workspace-scope?
  "True when dir is a container root: its .hive-project.edn declares
   `:type :workspace` or `:project-type :umbrella` (see
   `container-scope-config?`). Containers hold children, not code."
  [^java.io.File dir]
  (when dir
    (container-scope-config? (read-hive-project-edn dir))))

(def ^:private clj-build-files
  "Root build/manifest files that mark a directory as a Clojure project."
  #{"deps.edn" "project.clj" "bb.edn" "shadow-cljs.edn" "deps.cljs"})

(defn clojure-scope?
  "True when `dir` is a Clojure project worth scanning. Gate order
   (most authoritative first):

     1. `.hive-project.edn` `:language` — `:clojure` ⇒ yes; any other
        explicit language (`:python`, …) ⇒ no.
     2. No declared language: presence of a root build file
        (`deps.edn`/`project.clj`/`bb.edn`/`shadow-cljs.edn`/`deps.cljs`).

   Carto rides on clj-kondo/LSP var-defs, which only exist for Clojure
   source paths — so python/docs/empty descendants can only ever yield a
   0-form scan while still consuming an LSP-sidecar slot. Gating the
   workspace fan-out on this keeps the sidecar (and heap) for real code."
  [^java.io.File dir]
  (boolean
   (when dir
     (let [lang (:language (read-hive-project-edn dir))]
       (cond
         (= :clojure lang) true
         (some? lang)      false
         :else             (some #(.exists (java.io.File. dir ^String %))
                                 clj-build-files))))))

(defn clojure-descendant?
  "Resolve a descendant scope (project-id or path) to its dir and test
   `clojure-scope?`. Unresolvable scopes are treated as non-Clojure —
   a scope we cannot locate on disk cannot be scanned anyway."
  [scope]
  (clojure-scope? (scope->dir scope)))

(defn descendant-scopes-for
  "Return descendant project-ids for a workspace scope. Triggers a project-tree
   scan if the cache is empty for this workspace. nil/empty when the project
   tree namespace is unavailable or the workspace has no children."
  [scope ^java.io.File dir]
  (let [project-id (or (:project-id (read-hive-project-edn dir))
                       (when-let [q (project-tree-fn 'hive-mcp.project.tree/query-project-by-id)]
                         (r/rescue nil (:project/id (q scope)))))
        get-desc   (project-tree-fn 'hive-mcp.project.tree/get-descendant-scopes)
        scan-tree! (project-tree-fn 'hive-mcp.project.tree/scan-project-tree!)]
    (when (and project-id get-desc)
      (let [first-pass (r/rescue nil (get-desc project-id))]
        (if (seq first-pass)
          first-pass
          ;; Cache miss — populate the tree from disk, then retry once.
          (when scan-tree!
            (r/rescue nil (scan-tree! (.getAbsolutePath dir) {:max-depth 5}))
            (r/rescue nil (get-desc project-id))))))))

(def ^:private skip-descendant-dirs
  "Directory names never descended when discovering child projects on disk."
  #{"target" "node_modules" "classes" ".git" ".clj-kondo" ".lsp" ".cpcache"})

(defn disk-descendant-entries
  "Walk `root` for child projects declaring a :project-id in .hive-project.edn.
   Returns [{:scope project-id :dir File}] excluding `root` itself, to
   `max-depth` levels. The disk is the hierarchy's source of truth; this is
   what the project tree caches."
  [^java.io.File root max-depth]
  (letfn [(walk [^java.io.File d depth]
            (if (> depth max-depth)
              []
              (into []
                    (mapcat
                     (fn [^java.io.File c]
                       (if (and (.isDirectory c)
                                (not (.isHidden c))
                                (not (contains? skip-descendant-dirs (.getName c))))
                         (let [id (:project-id (read-hive-project-edn c))]
                           (cond-> (walk c (inc depth))
                             id (conj {:scope id :dir c})))
                         [])))
                    (or (.listFiles d) []))))]
    (walk root 1)))

(defn descendant-entries-for
  "Descendants of a workspace scope as [{:scope project-id :dir File}].

   The UNION of the host project tree and a walk of the workspace directory,
   disk entries winning on a shared id. The disk is the hierarchy's source of
   truth and the tree its cache: a member that declared itself after the tree
   was last scanned exists only on disk, and preferring the tree outright made
   it invisible to every fan-out until something rescanned the tree. Each
   entry carries its own dir, so the Clojure gate never needs a second
   id->path lookup."
  [scope ^java.io.File dir]
  (let [disk      (disk-descendant-entries dir 5)
        on-disk   (into #{} (map :scope) disk)
        from-tree (->> (descendant-scopes-for scope dir)
                       (remove on-disk)
                       (mapv (fn [s] {:scope s :dir (scope->dir s)})))]
    (into (vec disk) from-tree)))

(defn workspace-members
  "The project scopes a CONTAINER scope stands for, or nil when `scope` is not
   one: every descendant project that is not itself a container (a container's
   own members are already in the list, being descendants too). Not gated on
   language — a Go service is as much a member as a Clojure one.

   This is the one reading of `:type :workspace` as PARENT-OF-SCOPES: a write
   (`auto`) fans out over it, and a read opts in to it through `:scopes`."
  [scope]
  (when-let [dir (scope->dir scope)]
    (when (workspace-scope? dir)
      (->> (descendant-entries-for scope dir)
           (remove #(workspace-scope? (:dir %)))
           ;; a nested manifest re-declaring the workspace's own id is a copy
           (remove #(= (:scope %) (:project-id (read-hive-project-edn dir))))
           (map :scope)
           distinct
           vec
           not-empty))))

(defn expand-read-scopes
  "Expand every CONTAINER scope in `scopes` into itself plus its members
   (`workspace-members`), keeping order and dropping duplicates. Other scopes
   pass through. The opt-in for a cross-project read: a plain `:scope` on a
   workspace reads the workspace's own rows, `:scopes [workspace]` reads every
   project under it."
  [scopes]
  (into [] (comp (mapcat (fn [s] (cons s (r/rescue nil (workspace-members s)))))
                 (distinct))
        scopes))

(defn expand-workspace-scope
  "Expand a single scope. Workspace scopes fan out to descendant project-ids;
   non-workspace scopes pass through. A workspace with no descendants in the
   project tree AND none on disk logs a warning and passes through (let
   scan-project! fail loud rather than silently producing nothing)."
  [scope]
  (if-let [dir (scope->dir scope)]
    (if (workspace-scope? dir)
      (if-let [entries (seq (descendant-entries-for scope dir))]
        (let [{clj true skipped false} (group-by #(clojure-scope? (:dir %)) entries)
              clj-desc (mapv :scope clj)]
          (when (seq skipped)
            (log/info "carto scan: skipping" (count skipped)
                      "non-Clojure descendant(s):" (mapv :scope skipped)))
          (if (seq clj-desc)
            (do (log/info "carto scan: workspace scope" scope "expanded to"
                          (count clj-desc) "Clojure child project(s)")
                clj-desc)
            (do (log/warn "carto scan: workspace scope" scope
                          "has descendants but none are Clojure projects —"
                          "nothing to scan.")
                [])))
        (do (log/warn "carto scan: workspace scope" scope
                      "has no descendants in the project tree and none on disk."
                      "Run `project scan` first or scan a child directly.")
            [scope]))
      [scope])
    [scope]))
