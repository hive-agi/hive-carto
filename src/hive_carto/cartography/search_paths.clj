;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.search-paths
  "Scope-aware search-path resolution for file-IO carto commands.

   Bounds a filesystem search to a project's SOURCE roots and REFUSES to walk
   the server working directory. Handler-agnostic policy: any carto command
   that reads source off disk (structural-search, structural-grep, refs, ...)
   resolves its search paths here instead of defaulting to '.' — a bare search
   would recursively scan the whole server tree (incl. data/ konserve stores)
   and hang."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-carto.cartography.config :as config]
            [hive-shape.fs.ops :as file-ops]))

(defn path-source
  "Pure classifier: which input supplies a file-IO carto command's search paths?
   -> :file | :paths | :scope | :none. `:none` means REFUSE — no explicit path
   and no scope, so any default would recursively walk the server working
   directory (incl. data/ konserve stores) and hang. No IO."
  [{:keys [paths file scope directory]}]
  (cond
    (and (string? file) (seq file))  :file
    (string? paths)                  :paths
    (vector? paths)                  :paths
    (seq? paths)                     :paths
    (seq (str (or directory scope))) :scope
    :else                            :none))

(defn scope->search-paths
  "Resolve a carto :scope (project-id or abs path) to the project's ABSOLUTE
   index-root dirs — deps.edn :paths + alias :extra-paths + HCR-declared
   `:carto :source-roots` + on-disk src/test/dev fallback, minus any root
   matching the project's `:carto :ignore`. Bounds a file-IO search to a
   project's SOURCE — never the server cwd tree. Returns nil when the scope
   can't be resolved to a directory."
  [scope]
  (when-let [project-dir (some-> (config/resolve-scope-or-pwd scope)
                                 config/scope->project-dir)]
    (mapv #(str project-dir "/" %)
          (file-ops/resolve-index-roots project-dir
                                        {:ignore? (config/ignore-pred project-dir)}))))

(defn scope->base-search-paths
  "Resolve a carto :scope to the existing ABSOLUTE roots declared directly in
   deps.edn :paths. Alias :extra-paths, LSP/HCR roots, and src/test/dev
   fallbacks are deliberately excluded. This is the production-code view used
   by contract-density; malformed or absent deps.edn yields an empty vector.
   Returns nil only when the scope cannot resolve to a project directory."
  [scope]
  (when-let [project-dir (some-> (config/resolve-scope-or-pwd scope)
                                 config/scope->project-dir)]
    (let [deps-file (io/file project-dir "deps.edn")
          parsed    (try
                      (when (.isFile deps-file)
                        (edn/read-string (slurp deps-file)))
                      (catch Exception _ nil))
          ignore?   (config/ignore-pred project-dir)]
      (->> (:paths parsed)
           (filter string?)
           (remove str/blank?)
           distinct
           (remove ignore?)
           (map #(io/file project-dir %))
           (filter #(.isDirectory ^java.io.File %))
           (mapv str)))))

(defn- child-project-id
  "Project id declared by `dir`'s .hive-project.edn, the dir name when the
   descriptor is unreadable, nil when there is no descriptor."
  [^java.io.File dir]
  (let [f (io/file dir ".hive-project.edn")]
    (when (.isFile f)
      (or (try (let [id (:project-id (edn/read-string (slurp f)))]
                 (when (and (string? id) (not (str/blank? id))) id))
               (catch Exception _ nil))
          (.getName dir)))))

(defn aggregate-children
  "Project ids of the immediate child projects under the directory `scope`
   resolves to, sorted, or nil when it has none.

   An aggregate root (the ecosystem checkout holding many projects) carries a
   descriptor but no source of its own. The unconditional
   `<hive-root>/<project-id>` fallback in scope resolution can also point one
   level BELOW the root when the root's own name is the project id, so that
   parent is checked too."
  [scope]
  (when-let [project-dir (some-> (config/resolve-scope-or-pwd scope)
                                 config/scope->project-dir
                                 io/file)]
    (let [parent     (.getParentFile project-dir)
          candidates (cond-> [project-dir]
                       (and parent (= (.getName parent) (.getName project-dir)))
                       (conj parent))]
      (some (fn [^java.io.File d]
              (when (.isDirectory d)
                (not-empty (->> (.listFiles d)
                                (filter #(.isDirectory ^java.io.File %))
                                (keep child-project-id)
                                sort
                                vec))))
            candidates))))

(def ^:private aggregate-shown
  "How many child project ids an aggregate-root error names before eliding."
  12)

(defn aggregate-root-error
  "Actionable refusal for a scope that names an aggregate root: it has no
   source roots of its own, and fanning out over every child would lint the
   whole ecosystem in one call. Names the children and the :scopes fix."
  [scope children]
  (let [shown (take aggregate-shown children)
        more  (- (count children) (count shown))]
    (str ":scope " (pr-str scope) " is an aggregate root with " (count children)
         " child projects and no source roots of its own, so there is nothing to search"
         " in it directly. Name the projects instead: :scopes " (pr-str (vec shown))
         (when (pos? more) (str " (and " more " more)"))
         ", or pass one of them as :scope.")))

(defn resolve-search-paths
  "Compute concrete search paths for a file-IO carto command, priority
   :file > :paths > :scope-derived source roots. Returns {:paths [...]} or
   {:error msg}. NEVER silently defaults to '.'/the server cwd — a bare search
   would recursively walk the whole tree (incl. data/ stores) and hang.

   Scope-derived roots are checked against the filesystem. `scope->project-dir`
   ends in an unconditional `<hive-root>/<project-id>` fallback, so a project
   the project-tree does not know resolves to a plausible directory that is
   not there; the roots beneath it are then equally imaginary and every
   structural search over that scope returns zero. Zero from a directory that
   does not exist means \"could not look\", and reporting it as \"found
   nothing\" is the same silent-clean-codebase answer an unscanned index gives.
   A scope naming an AGGREGATE root (child projects, no source of its own) is
   refused with the child ids and the :scopes spelling; it does not fan out.
   Explicit :file / :paths are the caller's own assertion and are passed
   through unchecked."
  [{:keys [paths scope directory] :as params}]
  (case (path-source params)
    :file  {:paths [(:file params)]}
    :paths {:paths (cond (string? paths) [paths]
                         (vector? paths) paths
                         :else           (vec paths))}
    :scope (if-let [ps (scope->search-paths (or directory scope))]
             (let [existing (filterv #(.isDirectory (io/file (str %))) ps)
                   children (when (empty? existing)
                              (aggregate-children (or directory scope)))]
               (cond
                 (seq existing)
                 {:paths existing}

                 children
                 {:error (str "structural search: "
                              (aggregate-root-error (or directory scope) children))}

                 :else
                 {:error (str "structural search: :scope " (pr-str (or directory scope))
                              " resolved to source roots that do not exist on disk: "
                              (pr-str ps)
                              ". The project-id is most likely absent from the project tree, so "
                              "scope resolution fell back to <hive-root>/<project-id>. Register the "
                              "project (scan its .hive-project.edn) or pass :paths [...] / :file "
                              "explicitly.")}))
             {:error (str "structural search: could not resolve :scope "
                          (pr-str (or directory scope))
                          " to a project directory. Pass :scope <project-id-or-abs-path>, "
                          ":paths [...], or :file <path>.")})
    :none  {:error (str "structural search: refusing to walk the server working "
                        "directory. Pass :scope <project-id>, :paths [...], or :file "
                        "<path> — a bare search would recursively scan the entire tree "
                        "(including data/ konserve stores) and hang.")}))
