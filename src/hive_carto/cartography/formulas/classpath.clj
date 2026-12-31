;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.formulas.classpath
  "Pure core of the trusted target-classpath provenance resolver.

   Production verification must not trust a classpath handed in by a caller.
   This namespace decides, from DATA ONLY (no filesystem, no process, no
   environment read), whether each classpath entry of a target project is
   admissible, and records why.

   An entry is canonicalised against the recorded project root, then
   classified by provenance:

     :materialized-root     a root the verifier itself materialised
     :scoped-target-source  inside the target project root, or a trusted
                            scoped target source root
     :workspace-local-root  a trusted workspace :local/root
     :maven-artifact        one individual jar under the Maven repository
     :gitlib-artifact       one individual checkout under gitlibs

   Everything else is refused with a reason: broad mounts (an ancestor of
   the project, the home directory or a trusted root), special mounts
   (/proc, /dev, /sys, /run), config mounts (~/.config, ~/.ssh, /etc, ...),
   other paths under the home directory, unresolved relative entries,
   blank or malformed entries, and untrusted absolute paths.

   The result is closed Malli evidence (`Evidence`). A resolver that cannot
   prove every entry reports shortfalls instead of guessing; `gate` maps a
   shortfall to :needs-review in preview and :refused in apply.

   The side-effecting half (shelling `clojure -Spath`) lives behind
   `ITargetClasspathResolver`; this namespace only builds the command and
   the scrubbed environment as data (`spath-command`, `scrubbed-env`).
   Symlink resolution is the adapter's job: it supplies `:canonicalize-fn`
   (path string -> real path string) and this namespace never touches disk."
  (:require [clojure.string :as str]
            [malli.core :as m])
  (:import [java.io File]
           [java.nio.file InvalidPathException Path Paths]))

(def resolver-identity
  "Identity stamped on every piece of evidence this namespace produces."
  {:id :hive-carto/classpath-provenance
   :version 1})

(def provenances
  "Closed set of admissible provenance classes."
  [:materialized-root :scoped-target-source :workspace-local-root
   :maven-artifact :gitlib-artifact])

(def refusal-reasons
  "Closed set of reasons an entry is refused."
  [:blank-entry :invalid-path :unresolved-relative :broad-mount
   :special-mount :config-mount :home-mount :untrusted-path])

(def shortfalls
  "Closed set of shortfalls a resolution can report."
  [:project-root-unresolved :project-root-untrusted :trust-invalid
   :no-admissible-entries :refused-entries])

(def Entry
  "One admitted classpath entry."
  [:map {:closed true}
   [:raw :string]
   [:path :string]
   [:provenance (into [:enum] provenances)]])

(def Refusal
  "One refused classpath entry."
  [:map {:closed true}
   [:raw :string]
   [:reason (into [:enum] refusal-reasons)]])

(def Evidence
  "Closed evidence of a trusted classpath resolution."
  [:map {:closed true}
   [:resolver [:map {:closed true}
               [:id :keyword]
               [:version :int]]]
   [:status [:enum :resolved :shortfall]]
   [:project-root [:maybe :string]]
   [:aliases [:vector :keyword]]
   [:entries [:vector Entry]]
   [:refused [:vector Refusal]]
   [:shortfalls [:vector (into [:enum] shortfalls)]]
   [:classpath :string]])

(def Trust
  "Trusted roots, all absolute. Everything is optional except :home."
  [:map {:closed true}
   [:home :string]
   [:materialized-roots {:optional true} [:vector :string]]
   [:target-source-roots {:optional true} [:vector :string]]
   [:workspace-local-roots {:optional true} [:vector :string]]])

(def special-roots
  "Kernel and device mounts never admissible on a classpath."
  ["/proc" "/dev" "/sys" "/run"])

(def config-roots
  "Absolute config mounts never admissible on a classpath."
  ["/etc"])

(def home-config-names
  "Names directly under the home directory that hold configuration or
   credentials."
  [".config" ".ssh" ".gnupg" ".aws" ".claude" ".kube" ".docker" ".netrc"
   ".password-store" ".local" ".clojure"])

(def scrubbed-path
  "The only PATH a resolver subprocess may see."
  "/usr/bin:/bin")

(defn- ->path
  "Absolute normalised Path for `s`, or nil when `s` is not an absolute path."
  ^Path [s]
  (let [p (Paths/get ^String s (make-array String 0))]
    (when (.isAbsolute p)
      (.normalize p))))

(defn- under?
  "True when `child` equals or lives below `root`."
  [^Path child ^Path root]
  (.startsWith child root))

(defn- proper-ancestor?
  "True when `ancestor` is strictly above `descendant`."
  [^Path ancestor ^Path descendant]
  (and (not= ancestor descendant)
       (.startsWith descendant ancestor)))

(defn- roots->paths
  [roots]
  (into [] (keep #(some-> % ->path)) roots))

(defn- canonical-path
  "Canonicalise `raw` against `root-path` (a Path or nil). Returns
   {:path Path} or {:refuse reason}. `canonicalize-fn` is the adapter's
   symlink resolver; it defaults to identity. A resolved path containing the
   classpath separator is refused: it would split into several entries when
   the evidence classpath is joined."
  [raw ^Path root-path canonicalize-fn]
  (if (str/blank? raw)
    {:refuse :blank-entry}
    (try
      (let [p (Paths/get ^String raw (make-array String 0))
            abs (cond
                  (.isAbsolute p) (.normalize p)
                  root-path (.normalize (.resolve root-path p))
                  :else nil)]
        (if abs
          (let [real (canonicalize-fn (str abs))
                real-path (some-> real ->path)]
            (if (and real-path
                     (not (str/includes? (str real-path) File/pathSeparator)))
              {:path real-path}
              {:refuse :invalid-path}))
          {:refuse :unresolved-relative}))
      (catch InvalidPathException _ {:refuse :invalid-path})
      (catch Exception _ {:refuse :invalid-path}))))

(defn- home-config?
  [^Path path ^Path home]
  (boolean
   (some (fn [name] (under? path (.resolve home ^String name)))
         home-config-names)))

(defn- classify-path
  "Provenance keyword or refusal reason for an absolute normalised `path`."
  [^Path path {:keys [project ^Path home materialized targets locals]}]
  (let [trusted (cond-> (vec (concat materialized targets locals))
                  project (conj project))
        m2 (.resolve home ".m2/repository")
        gitlibs (.resolve home ".gitlibs/libs")
        jar? (str/ends-with? (str (.getFileName path)) ".jar")]
    (cond
      (some #(under? path (->path %)) special-roots)
      {:refuse :special-mount}

      (some #(under? path (->path %)) config-roots)
      {:refuse :config-mount}

      (home-config? path home)
      {:refuse :config-mount}

      (or (= 1 (.getNameCount path))
          (zero? (.getNameCount path))
          (= path home)
          (some #(proper-ancestor? path %) (conj trusted home)))
      {:refuse :broad-mount}

      (some #(under? path %) materialized)
      {:provenance :materialized-root}

      (and project (under? path project))
      {:provenance :scoped-target-source}

      (some #(under? path %) targets)
      {:provenance :scoped-target-source}

      (some #(under? path %) locals)
      {:provenance :workspace-local-root}

      (and jar? (under? path m2) (>= (- (.getNameCount path)
                                        (.getNameCount m2))
                                     4))
      {:provenance :maven-artifact}

      (and (under? path gitlibs) (>= (- (.getNameCount path)
                                        (.getNameCount gitlibs))
                                     3))
      {:provenance :gitlib-artifact}

      (under? path home)
      {:refuse :home-mount}

      :else
      {:refuse :untrusted-path})))

(defn- project-root-trusted?
  "A recorded project root must itself be narrow: not the filesystem root, a
   top-level directory, a special or config mount, the home directory or an
   ancestor of it. Otherwise every relative entry would be admitted as scoped
   target source under a broad mount."
  [^Path project ^Path home]
  (not (or (< (.getNameCount project) 2)
           (some #(under? project (->path %)) special-roots)
           (some #(under? project (->path %)) config-roots)
           (home-config? project home)
           (= project home)
           (proper-ancestor? project home))))

(defn classify-entry
  "Classify one raw classpath entry. Returns either
   {:raw :path :provenance} or {:raw :reason}. `ctx` is
   {:project <Path|nil> :home <Path> :materialized [Path] :targets [Path]
    :locals [Path] :canonicalize-fn f}."
  [raw {:keys [project canonicalize-fn] :as ctx}]
  (let [{:keys [path refuse]} (canonical-path raw project
                                              (or canonicalize-fn identity))]
    (if refuse
      {:raw raw :reason refuse}
      (let [{:keys [provenance refuse]} (classify-path path ctx)]
        (if refuse
          {:raw raw :reason refuse}
          {:raw raw :path (str path) :provenance provenance})))))

(defn resolve-evidence
  "Classify every entry of a target classpath and return closed `Evidence`.
   Input: {:project-root string-or-nil, :aliases [kw], :raw-entries [string],
           :trust Trust, :canonicalize-fn f (optional)}.
   Never throws on data problems: a bad project root, a bad trust home or
   bad entries become shortfalls and refusals. A project root that is itself
   a broad, special or config mount is refused (:project-root-untrusted) and
   admits nothing. Duplicate canonical paths are kept once."
  [{:keys [project-root aliases raw-entries trust canonicalize-fn]}]
  (let [home (try (some-> (:home trust) ->path)
                  (catch InvalidPathException _ nil))
        project-raw (try (some-> project-root ->path)
                         (catch InvalidPathException _ nil))
        project-ok? (boolean (and home project-raw
                                  (project-root-trusted? project-raw home)))
        project (when project-ok? project-raw)
        ctx {:project project
             :home home
             :materialized (roots->paths (:materialized-roots trust))
             :targets (roots->paths (:target-source-roots trust))
             :locals (roots->paths (:workspace-local-roots trust))
             :canonicalize-fn canonicalize-fn}
        rows (if home
               (mapv #(classify-entry % ctx) raw-entries)
               (mapv (fn [raw] {:raw (str raw) :reason :untrusted-path})
                     raw-entries))
        admitted (->> rows
                      (filter :provenance)
                      (reduce (fn [acc row]
                                (if (some #(= (:path row) (:path %)) acc)
                                  acc
                                  (conj acc row)))
                              []))
        refused (mapv #(select-keys % [:raw :reason])
                      (remove :provenance rows))
        shorts (cond-> []
                 (nil? home) (conj :trust-invalid)
                 (nil? project-raw) (conj :project-root-unresolved)
                 (and home project-raw (not project-ok?))
                 (conj :project-root-untrusted)
                 (empty? admitted) (conj :no-admissible-entries)
                 (seq refused) (conj :refused-entries))]
    {:resolver resolver-identity
     :status (if (empty? shorts) :resolved :shortfall)
     :project-root (some-> project-raw str)
     :aliases (vec aliases)
     :entries admitted
     :refused refused
     :shortfalls shorts
     :classpath (str/join File/pathSeparator (map :path admitted))}))

(defn valid-evidence?
  "True when `evidence` conforms to the closed `Evidence` schema."
  [evidence]
  (m/validate Evidence evidence))

(defn parse-classpath
  "Split a `clojure -Spath` output into its raw entries, dropping blanks
   produced by trailing separators."
  [classpath-string]
  (->> (str/split (str classpath-string) (re-pattern (File/pathSeparator)))
       (remove str/blank?)
       vec))

(defn gate
  "Map evidence to a verification verdict. Resolved evidence is :accepted.
   A shortfall is :needs-review in :preview and :refused in :apply; any
   other mode is refused outright."
  [evidence mode]
  (cond
    (and (= :resolved (:status evidence)) (#{:preview :apply} mode))
    {:verdict :accepted :mode mode}

    (= :preview mode)
    {:verdict :needs-review :mode mode :shortfalls (:shortfalls evidence)}

    :else
    {:verdict :refused :mode mode :shortfalls (:shortfalls evidence)}))

(defn scrubbed-env
  "The bounded environment a resolver subprocess runs under: a fixed PATH,
   the given HOME, and a locale. No inherited MCP, nREPL, CIDER, credential
   or JAVA-option variable can reach it because nothing is copied from the
   parent environment."
  [home]
  {"HOME" home
   "PATH" scrubbed-path
   "LANG" "C.UTF-8"})

(defn- alias-name-ok?
  [alias-kw]
  (and (keyword? alias-kw)
       (nil? (namespace alias-kw))
       (not (str/blank? (name alias-kw)))
       (every? #(or (Character/isLetterOrDigit (char %)) (#{\- \_} (char %)))
               (name alias-kw))))

(defn spath-command
  "Build the `clojure -Spath` command as data. The executable must be an
   absolute path and every alias a simple keyword. Returns
   {:ok {:argv :dir :env}} or {:error reason}."
  [{:keys [executable aliases project-root home]}]
  (cond
    (not (and (string? executable) (some? (try (->path executable)
                                               (catch InvalidPathException _
                                                 nil)))))
    {:error :executable-not-absolute}

    (not (every? alias-name-ok? aliases))
    {:error :invalid-alias}

    (not (and (string? project-root)
              (try (some? (->path project-root))
                   (catch InvalidPathException _ false))))
    {:error :project-root-not-absolute}

    (not (and (string? home) (some? (try (->path home)
                                         (catch InvalidPathException _
                                           nil)))))
    {:error :home-not-absolute}

    :else
    {:ok {:argv (cond-> [executable "-Spath"]
                  (seq aliases)
                  (conj (str "-A:" (str/join ":" (map name aliases)))))
          :dir project-root
          :env (scrubbed-env home)}}))

(defprotocol ITargetClasspathResolver
  "Boundary for deriving a target classpath from project-owned scope.
   Implementations may shell out; they must return `Evidence` produced by
   `resolve-evidence` and never trust caller-supplied classpath data."
  (resolve-classpath [this session opts]
    "Return closed Evidence for the target project of `session`."))

(defn resolver->fn
  "Adapt an ITargetClasspathResolver to the `(fn [session opts])` shape the
   verification formula's :target-classpath-resolver option takes."
  [resolver]
  (fn [session opts]
    (resolve-classpath resolver session opts)))
