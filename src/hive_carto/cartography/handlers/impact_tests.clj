;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.impact-tests
  "Boundary for `carto impact-tests`: from a set of changed files, or a git
   range, to the test namespaces that must run.

   The SELECTION is `query.impact-tests` (pure). This namespace is the only
   place that reads the world, and it reads it through seams, so a test
   substitutes one instead of redefining a var:

     :entries-fn    scope -> [{:id :tags}]      the indexed carto entries, read
                                                through resolve/query-memory.
     :edges-fn      scope -> [[from-id to-id]]  the :carto slot's :depends-on
                                                edges, read with slots/query.
     :ns-deps-fn    root -> {ns [ns ..]}        the repo's ns :require adjacency
                                                over source, through the relocate
                                                IRepoFs and INsLayering ports.
     :runner        an injected IGitRunner; else git.history/*runner*, read
                    at CALL time.
     :fs :layering  injected port impls.
     :staleness-probe / :index-probe
                    injected StalenessProbe / IndexHealthProbe; else the
                    active ones.

   Every path is keyed REPO-RELATIVE inside the graph (the root is
   normalized first), so a trailing-slash :directory, a worktree row whose
   file: tag names the parent checkout, and a relative changed file all meet
   on one key.

   Params:
     :files and/or :paths   changed files (abs, or relative to the repo root)
     :base + :head          a git range; expands to `git diff --name-only
                            <base>...<head>` (:head defaults to HEAD)
     :scope or :directory   project-id or abs path of the repo
     :depth                 hop cap on the reverse :depends-on closure (default
                            unbounded)

   It FAILS LOUD rather than answering an empty :tests it cannot stand behind:
   an unindexed scope (no :depends-on edges), a stale index and an unresolvable
   scope each answer an :error with the edge-index verdict. A changed file the
   graph cannot place (:unresolved-files: a resource, a vanished file under no
   source root) or holds no indexed qn for (:unindexed-files) makes the answer
   :complete? false and :run-all? true: a gate MUST then run every test. So
   does a GLOBAL changed file (data_readers.clj*, user.clj*, a .clj* under a
   resources root: :global-file), and a changed namespace no namespace
   requires while the repo holds a non-literal require/requiring-resolve/
   resolve/load (:dynamic-load, the loaders under :dynamic-loaders).

   Every Clojure file is read ONCE per call (`ns-facts/source-facts`): its ns
   or in-ns, its ns-form requires (whole-clause #? and #?@ expanded,
   :require-macros and :use-macros included), the literal targets of load
   calls anywhere in the file, and its :import classes, each mapped to the
   namespace that gen-classes, defrecords or deftypes it (else its package).

   A deleted or renamed-away source (git-range mode diffs with --no-renames,
   so a rename lists its old path) is placed by its PATH under a source or test
   root, and its namespace seeds the require closure, so a namespace that
   still :requires it is selected (:vanished-files)."
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [hive-carto.artisan.carto.read.edge-helpers :as edge-helpers]
            [hive-carto.artisan.carto.read.resolve :as resolve]
            [hive-carto.cartography.config :as config]
            [hive-carto.cartography.handlers.answer-rows :as answer-rows]
            [hive-carto.cartography.handlers.common :as common]
            [hive-carto.cartography.query.impact-tests :as impact-tests]
            [hive-carto.cartography.slots :as slots]
            [hive-carto.cartography.staleness :as staleness]
            [hive-carto.git.history :as history]
            [hive-carto.git.history.port :as git-port]
            [hive-carto.relocate.plugin.fs :as fs]
            [hive-carto.relocate.port :as port]
            [hive-shape.fs.source-exts :as ext]
            [hive-carto.cartography.query.ns-facts :as nf]))

;;; ---------------------------------------------------------------------------
;;; Promote: pure
;;; ---------------------------------------------------------------------------

(defn- as-vec
  "A params value as a vector of non-blank strings. Pure."
  [x]
  (cond
    (nil? x)    []
    (string? x) (if (str/blank? x) [] [x])
    (coll? x)   (into [] (comp (map str) (remove str/blank?)) x)
    :else       [(str x)]))

(defn ref-ok?
  "True when `s` is a git revision name that cannot be read as an option.
   Pure."
  [s]
  (boolean (and (string? s)
                (re-matches #"^[0-9A-Za-z._/~^@{}][0-9A-Za-z._/~^@{}-]*$" s))))

(defn relative-path
  "`path` relative to `root`, or nil when it lies outside `root`. A relative
   `path` is read against `root`. Pure."
  [root path]
  (let [rootp (.normalize (.toAbsolutePath (.toPath (java.io.File. ^String root))))
        p     (.toPath (java.io.File. ^String path))
        abs   (.normalize (if (.isAbsolute p) p (.resolve rootp p)))]
    (when (.startsWith abs rootp)
      (let [rel (str (.relativize rootp abs))]
        (when-not (str/blank? rel) rel)))))

(defn- tag-of
  "The value of `prefix` in a carto entry's tag vector, or nil. Pure."
  [prefix tags]
  (some (fn [t]
          (let [s (str t)]
            (when (str/starts-with? s prefix) (subs s (count prefix)))))
        tags))

(def ^:private test-form-tag
  "A carto `form:` tag that defines a test: deftest (and deftest-*), defspec,
   deftrifecta."
  #"^form:def(test|spec|trifecta)")

(defn- entry-index
  "PURE. {:qns-by-file :ns-by-qn :id->qn :deftest-nses} over carto entries.
   EVERY entry id maps to its qn, so two rows for one qn (a worktree row and
   its parent's, or a re-minted id) both resolve the edges keyed by them.
   :deftest-nses holds every namespace with an indexed test form."
  [entries]
  (reduce (fn [acc {:keys [id tags]}]
            (let [q (tag-of "qn:" tags) n (nf/unquote-ns (tag-of "ns:" tags)) f (tag-of "file:" tags)
                  t? (some #(re-find test-form-tag (str %)) tags)]
              (cond-> acc
                (and q f)  (update-in [:qns-by-file f] (fnil conj #{}) q)
                (and q n)  (assoc-in [:ns-by-qn q] n)
                (and q id) (assoc-in [:id->qn (str id)] q)
                (and n t?) (update :deftest-nses conj n))))
          {:qns-by-file {} :ns-by-qn {} :id->qn {} :deftest-nses #{}}
          entries))

(defn- reverse-deps
  "PURE. {qn #{dependent-qn}} from id-keyed [from to] edges."
  [id->qn edges]
  (reduce (fn [acc [from to]]
            (let [fq (get id->qn (str from)) tq (get id->qn (str to))]
              (if (and fq tq (not= fq tq)) (update acc tq (fnil conj #{}) fq) acc)))
          {}
          edges))

(defn- root-prefix
  "A repo-relative root as a path prefix: `src` is `src/`, `.` and `` are ``.
   Pure."
  [r]
  (let [r (str/replace (str r) #"^\./?|/+$" "")]
    (if (str/blank? r) "" (str r "/"))))

(defn- stem->ns
  "The namespace a path stem names (`acme/old_mid` is `acme.old-mid`), or nil
   for a blank stem or one with a dot (not a namespace path). Pure."
  [stem]
  (when-not (or (str/blank? stem) (str/includes? stem "."))
    (-> stem (str/replace "/" ".") (str/replace "_" "-"))))

(defn- ns-under-prefix
  "The namespace `rel` (ending in `ext`) names under root prefix `p`, or nil
   when it does not lie under `p`. Pure."
  [rel ext p]
  (when (str/starts-with? rel p)
    (stem->ns (subs rel (count p) (- (count rel) (count ext))))))

(defn path->ns
  "The namespace a repo-relative Clojure source path names under the first of
   `roots` (repo-relative source or test roots, longest first) that contains
   it: `src/acme/old_mid.clj` under `src` is `acme.old-mid`. nil when the path
   is not a Clojure source or lies under no root. Pure."
  [roots rel]
  (let [rel (str rel)
        ext (some #(when (str/ends-with? rel %) %) ext/clojure-syntax-exts-ordered)]
    (when ext
      (some #(ns-under-prefix rel ext (root-prefix %))
            (sort-by (comp - count root-prefix) roots)))))

(defn graph-from
  "PURE. The impact-tests GRAPH built from the reads:

     entries        [{:id :tags}]       indexed carto entries
     edges          [[from-id to-id]]   :depends-on edges, id endpoints
     ns-deps        {ns [ns ..]}        the repo's ns :require adjacency
     ns-files       {ns file}           the file each ns is declared in
     nses-by-file   {file #{ns}}        (optional) EVERY ns a file declares
     dynamic-nses   #{ns}               (optional) nses that load code by a
                                        name the reader cannot see
     changed-files  [file ..]           (optional) the changed files
     source-roots   [rel-root ..]       (optional) source and test roots

   A qn is its `qn:` tag, its namespace its `ns:` tag, its file its `file:`
   tag. A TEST namespace is one named `*-test` or one with an indexed test
   form (deftest, defspec, deftrifecta); a helper namespace in a test file is
   not a test, but the require closure still runs through it. :ns-requires
   keeps every namespace, so a require chain through a non-test namespace is
   followed. A changed file no namespace declares on disk (deleted, renamed
   away) is placed by its PATH under a source root (:path-ns-by-file)."
  [{:keys [entries edges ns-deps ns-files nses-by-file dynamic-nses changed-files source-roots
           undeclared-files undeclared-tests data-reads test-form-nses]}]
  (let [{:keys [id->qn deftest-nses] :as idx} (entry-index entries)
        test-ns? (fn [n] (or (impact-tests/test-ns-name? n) (contains? deftest-nses n)
                             (contains? (set test-form-nses) n)))
        ns-by-file (into {} (map (fn [[n f]] [f (str n)])) ns-files)]
    (assoc (dissoc idx :id->qn :deftest-nses)
           :id->qn          id->qn
           :undeclared-files (set undeclared-files)
           :undeclared-tests (vec (sort undeclared-tests))
           :data-reads      (or data-reads {})
           :dependents      (reverse-deps id->qn edges)
           :ns-requires     (into {} (map (fn [[from tos]] [(str from) (set (map str tos))])) ns-deps)
           :ns-by-file      ns-by-file
           :nses-by-file    (or nses-by-file {})
           :dynamic-nses    (into (sorted-set) (map str) dynamic-nses)
           :path-ns-by-file (into {} (keep (fn [f]
                                             (when-not (contains? ns-by-file f)
                                               (some->> (path->ns source-roots f) (vector f)))))
                                  changed-files)
           :test-nses       (into #{} (comp (map str) (filter test-ns?)) (keys ns-files))
           :test-file-by-ns (into {} (map (fn [[n f]] [(str n) f])) ns-files))))

;;; ---------------------------------------------------------------------------
;;; Collect (the only effectful half)
;;; ---------------------------------------------------------------------------

(defn- resolve-root
  "Absolute repo root for an explicit path or a resolvable scope; nil when
   neither resolves. Not normalized here: every path the handler compares goes
   through `relative-path`, which normalizes both sides."
  [{:keys [root directory scope]}]
  (some-> (or (some-> (or root directory) str not-empty)
              (some-> (config/resolve-scope-or-pwd scope) config/scope->project-dir))
          (java.io.File.)
          (.getAbsolutePath)))

(defn- entries-fn-default
  "The scope's carto entries (id + tags) through resolve/query-memory, read
   over EVERY bucket the scope resolves to: the same buckets
   `edges-fn-default` reads, so in a worktree an edge whose endpoint is a
   parent-scope row still finds that row's qn. [] when the store answers
   nothing."
  [scope]
  (let [{:keys [pid scopes]} (resolve/resolve-scope scope)]
    (or (resolve/query-memory ["carto"] pid :limit :all :scopes (vec scopes)
                              :output-fields ["id" "tags"])
        [])))

(defn- edges-fn-default
  "The scope's :depends-on edges as [[from-id to-id]], out of the :carto slot,
   over every scope bucket the scope resolves to. nil when no store provides
   :query."
  [scope]
  (when (slots/available? :query)
    (let [buckets (:scopes (resolve/resolve-scope scope))]
      (if (seq buckets)
        (slots/query :carto
                     '[:find ?f ?t
                       :in $ [?scope ...]
                       :where
                       [?e :kg-edge/scope ?scope]
                       [?e :kg-edge/relation :depends-on]
                       [?e :kg-edge/from ?f]
                       [?e :kg-edge/to ?t]]
                     [(vec buckets)])
        (slots/query :carto
                     '[:find ?f ?t
                       :where
                       [?e :kg-edge/relation :depends-on]
                       [?e :kg-edge/from ?f]
                       [?e :kg-edge/to ?t]])))))

(defn- test-roots
  "Absolute test and dev directories under `root`: every deps.edn alias
   :extra-paths entry that exists AND lies inside `root`, plus a test dir when
   present. TEST roots are not index roots, so the ns declarations of the tests
   would otherwise be invisible to the selector. An :extra-paths entry that
   escapes the root (`../sibling`, an absolute path elsewhere) is ignored: the
   selector never reads a namespace outside the repo it answers for."
  [root]
  (let [deps-file (java.io.File. ^String (str root "/deps.edn"))
        inside    (fn [p] (some->> (relative-path root (str p)) (str root "/")))
        from-deps (when (.exists deps-file)
                    (try (let [deps    (clojure.edn/read-string (slurp deps-file))
                               aliases (:aliases deps)]
                           (for [[_ a] aliases
                                 :when (map? a)
                                 p (concat (:extra-paths a) (:paths a))
                                 :when (string? p)
                                 :let [abs (inside p)]
                                 :when (and abs (.isDirectory (java.io.File. ^String abs)))]
                             abs))
                         (catch Exception _ nil)))
        disk-test (let [f (java.io.File. ^String (str root "/test"))]
                    (when (.isDirectory f) [(.getAbsolutePath f)]))]
    (vec (distinct (concat from-deps disk-test)))))

(defn- clojure-file?
  "True when `f` has a Clojure-dialect extension. Pure."
  [f]
  (boolean (some #(str/ends-with? (str f) %) ext/clojure-syntax-exts-ordered)))

(defn- repo-files
  "Every file the selector reads, through the IRepoFs port: the index roots'
   source files, then every file under the repo's TEST roots (deps.edn :test
   and :dev :extra-paths, and a test dir), because a test namespace is not an
   index root. Only files INSIDE the repo: a root that escapes it
   (`../sibling`) would inject a foreign namespace."
  [root fsp]
  (let [repo  {:repo/root root
               :repo/source-roots (port/-source-roots fsp {:repo/root root})}
        tests (mapcat (fn [d]
                        (->> (file-seq (java.io.File. ^String d))
                             (filter #(.isFile ^java.io.File %))
                             (map #(.getAbsolutePath ^java.io.File %))))
                      (test-roots root))]
    (into [] (filter #(relative-path root (str %)))
          (distinct (concat (port/-source-files fsp repo) tests)))))

(defonce ^:private facts-cache
  ;; {abs-file [mtime size facts]}: `ns-facts/source-facts` of a file whose
  ;; mtime AND size are unchanged since it was last read. A miss (new file,
  ;; touched file, a file the port serves that is not on disk) reads again.
  (atom {}))

(def ^:private facts-cache-cap
  "Entries kept before the cache is dropped whole (several repos' worth)."
  50000)

(defn- file-facts
  "[abs-file facts] for one Clojure file, read through the IRepoFs port, or
   nil when it cannot be read. Served from `facts-cache` while the file's
   mtime and size match the cached read; a file the port serves that is not
   on disk is never cached."
  [fsp f]
  (let [jf    (java.io.File. ^String (str f))
        stamp (when (.isFile jf) [(.lastModified jf) (.length jf)])
        hit   (get @facts-cache f)]
    (if (and stamp (= stamp (pop hit)))
      [f (peek hit)]
      (when-let [src (try (port/-read-file fsp f) (catch Throwable _ nil))]
        (let [facts (nf/source-facts src)]
          (when stamp
            (when (> (count @facts-cache) facts-cache-cap) (reset! facts-cache {}))
            (swap! facts-cache assoc f (conj stamp facts)))
          [f facts])))))

(defn- scan-repo
  "{abs-file facts} for every Clojure-dialect file of the repo: each file is
   read ONCE through the IRepoFs port and read once by `ns-facts/source-facts`
   (its ns, requires, imports, classes and dynamic loads), in parallel chunks,
   and served from `facts-cache` while its mtime and size are unchanged.
   Every later read of the call (ns pairs, ns deps, dynamic namespaces) is
   derived from it."
  [root params]
  (let [fsp   (or (:fs params) (fs/->fs))
        files (filterv clojure-file? (repo-files root fsp))]
    (into {}
          (comp cat (keep identity))
          (pmap (fn [chunk] (mapv #(file-facts fsp %) chunk))
                (partition-all 64 files)))))

(defn- nses-of
  "PURE. Every namespace one file's `facts` declare: its first declaration and
   every other ns/in-ns form in it (a file with two ns forms declares both)."
  [{n :ns ns* :nses}]
  (into [] (comp (remove str/blank?) (distinct)) (concat (when n [n]) ns*)))

(defn- ns-pairs-of
  "PURE. [[ns file]] for every namespace a scanned file declares (an ns form or
   an in-ns, unquoted). Two files may declare one namespace (a file loaded
   with `load` that starts with in-ns), and one file may declare two: every
   pair is kept."
  [scan]
  (into [] (mapcat (fn [[f facts]] (map #(vector % f) (nses-of facts)))) (sort scan)))

(defn- dynamic-nses-of
  "PURE. The namespaces (every one a file declares; with none declared, the
   file) of `scan` that load code by a name the reader cannot see: a
   non-literal load target, or a load the reader cannot map (`load-guard`)."
  [scan]
  (into (sorted-set) (mapcat (fn [[f {d? :dynamic? :as facts}]] (when d? (or (seq (nses-of facts)) [f])))) scan))

(defn class-index
  "PURE. {class ns}: the namespace that defines each class of `scan` by
   :gen-class, gen-class, defrecord, deftype, definterface or defprotocol."
  [scan]
  (into {} (for [[_ {:keys [ns classes]}] scan :when ns, c classes] [c ns])))

(defn import-nses
  "PURE. The namespaces `imports` (fully qualified class names) depend on: the
   namespace that defines each class (`classes`, a `class-index`), else the
   namespace its package demunges to when one is `declared`. A JDK or library
   class names none."
  [classes declared imports]
  (keep (fn [c]
          (or (get classes c)
              (let [n (-> (str/replace c #"\.[^.]*$" "") (str/replace "_" "-"))]
                (when (contains? declared n) n))))
        imports))

(declare source-roots-of)

(defn- load-file-ns
  "The require-graph node a literal `(load-file path)` loads. The path is read
   against the repo root, as a JVM started there reads it: the namespace the
   file at that path declares; for a scanned file that declares NONE (a
   dev/run.clj script, a .bb fixture) its repo-relative path, the node
   `ns-deps-of` keys that file's own requires under, so a change to what the
   script requires reaches the test that load-files it; else the namespace
   its path names under a source root."
  [root roots scan path]
  (let [rel (relative-path root (str path))
        abs (some->> rel (str root "/"))]
    (if-let [facts (get scan abs)]
      (or (:ns facts) rel)
      (some->> rel (path->ns roots)))))

(defn- layering-deps
  "{ns [ns ..]} from the injected :layering INsLayering port, or nil."
  [root params pairs]
  (when-let [lyr (:layering params)]
    (port/-ns-deps lyr {:repo/root root
                        :repo/source-roots (port/-source-roots (or (:fs params) (fs/->fs))
                                                               {:repo/root root})}
                   pairs)))

(defn- ns-deps-of
  "The repo's require adjacency over `scan` (computed once per call): for every
   declared namespace, EVERY namespace it loads - its ns-form requires
   (reader conditionals expanded, :require-macros included), the literal
   targets of require/requiring-resolve/resolve/load calls anywhere in the
   file, and the namespace that defines each class it imports - including one
   no file declares any more (a stale require of a deleted or renamed
   namespace is exactly what a vanished change must reach). A file declaring
   several namespaces gives each the whole file's loads. A file declaring
   NONE is keyed by its repo-relative path (the node `load-file-ns` and the
   dynamic loaders name it by), so its requires are never dropped. An
   injected :layering INsLayering port is unioned in."
  [root params scan]
  (let [classes  (class-index scan)
        declared (into #{} (mapcat nses-of) (vals scan))
        port     (layering-deps root params (ns-pairs-of scan))
        roots    (source-roots-of root params)
        deps     (reduce (fn [acc [f {:keys [requires imports load-files] :as facts}]]
                           (let [ds (concat requires (import-nses classes declared imports)
                                            (keep #(load-file-ns root roots scan %) load-files))]
                             (reduce #(update %1 %2 (fnil into #{}) ds)
                                     acc
                                     (or (seq (nses-of facts)) (some-> (relative-path root (str f)) vector)))))
                         {}
                         scan)]
    (into {} (map (fn [[n ds]] [n (disj (into ds (map str) (get port n)) n)])) deps)))

(defn- git-changed-files
  "Repo-relative paths a `base...head` diff touched, through the IGitRunner
   port (`:runner`, else `git.history/*runner*`, read at call time). Rename
   detection is OFF (--no-renames): a rename lists BOTH its old path (a
   deletion, whose namespace seeds the require closure) and its new one.
   Returns {:files [...]} or {:error msg}."
  [root base head runner]
  (cond
    (not (ref-ok? base)) {:error (str "not a revision: " base)}
    (not (ref-ok? head)) {:error (str "not a revision: " head)}
    :else
    (let [port-runner (or runner history/*runner*)
          res         (git-port/run-git port-runner root
                                        ["diff" "--name-only" "--no-renames" (str base "..." head)])]
      (if (:ok res)
        {:files (into [] (comp (map str/trim) (remove str/blank?))
                      (str/split-lines (str (:ok res))))}
        {:error (str "git diff failed: " (or (:message res) (:error res) "unknown"))}))))

(defn collect-changed
  "The changed files `params` ask for: :files or :paths, else the git
   :base..:head range. Returns {:files [rel-path ...] :source :files|:git-range}
   or {:error msg}."
  [params root]
  (let [explicit (as-vec (or (:files params) (:paths params)))
        base     (some-> (:base params) str)
        head     (some-> (or (:head params) "HEAD") str)]
    (cond
      (seq explicit)
      (let [rels (map (fn [p] [p (relative-path root p)]) explicit)
            out  (seq (keep (fn [[p rel]] (when-not rel p)) rels))]
        (if out
          {:error (str "paths outside " root ": " (str/join ", " out))}
          {:files (mapv second rels) :source :files}))

      (:base params)
      (let [res (git-changed-files root base head (:runner params))]
        (if (:error res) res (assoc res :source :git-range)))

      :else
      {:error "Provide changed files (:files or :paths) or a git range (:base, optional :head)."})))

(defn- edge-layer-verdict
  "The edge-index verdict for a scope whose edge layer answered no row."
  [scope]
  (let [v (answer-rows/edge-index-verdict
           {:scope       scope
            :edges?      (edge-helpers/scope-has-edges? scope)
            :project-dir (config/scope->project-dir (config/resolve-scope-or-pwd scope))})]
    (cond
      (false? (:indexed? v)) (cond-> v (not (:reason v)) (assoc :reason :no-indexed-edges))
      (nil? v)               {:indexed? false :reason :undetermined}
      :else                  {:indexed? false :reason :no-indexed-edges})))

(defn- scope-verdict
  "The edge-index verdict for the scope, in the handlers.edge-index shape.
   nil when the graph is usable, else the verdict naming WHY it is blind:

     :no-indexed-edges    the edge layer answers no :depends-on edge
     :no-indexed-entries  edges, but no entry row the scope reads
     :edges-unresolved    edges and entries, but no edge resolves to two of
                          those entries (the two reads disagree on the scope)
     :degraded-no-edges   the last scan was source-only and wrote no call edge
     :undetermined        the probe could not run

   `reads` holds :edges and :entries, `graph` the built graph, `health` the
   index-health report."
  [scope {:keys [edges entries]} graph health]
  (cond
    (empty? edges)
    (edge-layer-verdict scope)

    (empty? entries)
    {:indexed? false :reason :no-indexed-entries :edges (count edges)}

    (empty? (:dependents graph))
    {:indexed? false :reason :edges-unresolved :edges (count edges) :entries (count entries)}

    (and (true? (:degraded? health)) (zero? (long (or (:call-edges health) 0))))
    {:indexed? false :reason :degraded-no-edges :index-health health}))

(defn- file-key
  "`file` relative to the first of `roots` that contains it, else `file`. The
   graph is keyed by repo-relative paths, so a worktree row whose `file:` tag
   names the PARENT checkout and a changed file named in the worktree meet on
   the same key. Pure."
  [roots file]
  (or (some #(when % (relative-path % file)) roots) file))

(defn- probe-param
  "The injected probe in `params` under `k` when it satisfies `proto`, else
   nil (an MCP caller cannot pass one, so the active probe answers)."
  [params k proto]
  (let [p (get params k)] (when (and p (satisfies? proto p)) p)))

(defn- source-roots-of
  "Repo-relative source and test roots of `root`: the IRepoFs source roots plus
   the test roots (`test-roots`), the roots a vanished file's namespace is read
   from its path against."
  [root params]
  (let [fsp (or (:fs params) (fs/->fs))]
    (vec (distinct
          (concat (keep #(relative-path root (str %))
                        (try (port/-source-roots fsp {:repo/root root}) (catch Throwable _ nil)))
                  (keep #(relative-path root %) (test-roots root)))))))

(defn- rekey-tags
  "A carto entry's tags with its `file:` tag keyed repo-relative against
   `roots`."
  [roots tags]
  (mapv (fn [t]
          (let [s (str t)]
            (if (str/starts-with? s "file:")
              (str "file:" (file-key roots (subs s 5)))
              s)))
        tags))

(defn- existing-rels
  "The repo-relative paths of `ps` (path-like literals) that exist under
   `root`, a file or a directory. Impure: reads the filesystem."
  [root ps]
  (into (sorted-set)
        (keep #(let [rel (relative-path root (str/replace % #"^\./" ""))]
                 (when (and rel (.exists (java.io.File. ^String (str root "/" rel)))) rel)))
        ps))

(defn data-reads-of
  "{ns #{rel-path}}: the repo trees each namespace of `scan` may read as DATA,
   so a change under one selects it (a test) or seeds the require closure at
   it (a helper):

     test code (under a test root, named *_test, or defining a test) - every
     path-like string literal that EXISTS under `root`, and EVERY root of
     `roots` when it enumerates code with no literal to bound it
     (:reads-all?: all-ns, loaded-libs, user.dir, a computed file root);

     any other namespace that opens files (:opens-files?) - its existing
     path literals, so a gate that calls a src helper holding `src` is
     reached through the helper.

   Over-approximate: a string that only happens to name a path selects too,
   never the reverse. `.` is not read as a path: it is far more often a
   separator than a tree."
  [root roots scan]
  (into {}
        (mapcat (fn [[f {ps :paths t? :test-forms? all? :reads-all? open? :opens-files? :as facts}]]
                  (let [test? (or t? (impact-tests/test-file? (relative-path root (str f))))
                        rels  (cond-> (if (or test? open?) (existing-rels root ps) (sorted-set))
                                (and test? all?) (into (map str) roots))]
                    (when (seq rels) (map #(vector % rels) (nses-of facts))))))
        scan))

(defn- index-reads
  "The world reads of one call: entries, edges, and ONE scan of the repo's
   Clojure files (each read once), from which the ns pairs, the ns deps and
   the dynamic loaders all derive. Paths are keyed repo-relative against
   `roots`. An injected :ns-deps-fn (params -> {ns [ns ..]}) replaces the
   scan's ns deps."
  [params root scope' roots]
  (let [entries ((or (:entries-fn params) entries-fn-default) scope')
        edges   ((or (:edges-fn params) edges-fn-default) scope')
        scan    (scan-repo root params)
        ns-deps (if-let [f (:ns-deps-fn params)] (f params) (ns-deps-of root params scan))
        sroots  (source-roots-of root params)
        pairs   (ns-pairs-of scan)]
    {:entries      (mapv #(update % :tags (partial rekey-tags roots)) entries)
     :edges        edges
     :ns-deps      ns-deps
     :ns-files     (into {} (map (fn [[n f]] [n (file-key roots f)])) pairs)
     :nses-by-file (reduce (fn [m [n f]] (update m (file-key roots f) (fnil conj (sorted-set)) n)) {} pairs)
     :dynamic-nses (into (sorted-set) (map #(file-key roots %)) (dynamic-nses-of scan))
     :source-roots sroots
     :undeclared-files (into (sorted-set) (keep (fn [[f {n :ns}]] (when-not n (file-key roots f)))) scan)
     :undeclared-tests (into (sorted-set)
                             (keep (fn [[f {n :ns t? :test-forms?}]] (when (and t? (not n)) (file-key roots f))))
                             scan)
     :test-form-nses (into #{} (mapcat (fn [[_ {t? :test-forms? :as facts}]] (when t? (nses-of facts)))) scan)
     :data-reads   (data-reads-of root sroots scan)}))

(defn handle-impact-tests
  "Changed files (or a git range) -> the test namespaces that must run.
   Read-only. Fails loud on an unindexed, blind, degraded or stale index."
  [{:keys [scope directory depth] :as params}]
  (if-let [root (resolve-root params)]
    (let [scope'  (config/resolve-scope-or-pwd (or scope directory root))
          changed (collect-changed params root)]
      (if-let [e (:error changed)]
        (common/error-result e)
        (let [files    (:files changed)
              parent   (some-> (resolve/resolve-scope scope') :parent
                               config/scope->project-dir)
              reads    (index-reads params root scope' [root parent])
              graph    (graph-from (assoc reads :changed-files files))
              health   (staleness/index-health
                        (or (probe-param params :index-probe staleness/IndexHealthProbe)
                            (staleness/default-index-probe))
                        scope')
              verdict  (scope-verdict scope' reads graph health)
              stale    (staleness/marker
                        (or (probe-param params :staleness-probe staleness/StalenessProbe)
                            (staleness/active-probe))
                        scope')
              depth'   (some-> depth str not-empty parse-long)
              result   (impact-tests/impact-tests graph files {:depth depth'})
              answer   (assoc result
                              :command        "impact-tests"
                              :scope          root
                              :changed-files  files
                              :changed-source (:source changed))]
          (cond
            (false? (:indexed? verdict))
            (common/error-result
             (str "scope " scope' " cannot answer impact-tests (" (name (:reason verdict))
                  "): the carto graph has no usable :depends-on edges for it. Run"
                  " `carto auto :directory " root "` first.")
             {:index verdict :scope scope' :changed-files files})

            (true? (:stale? stale))
            (common/error-result
             (str "scope " scope' " is STALE (" (:files-changed stale)
                  " file(s) changed since the last scan), so the graph answers about the"
                  " old code. Run `carto sync :scope " scope' "` first.")
             {:staleness stale :scope scope' :changed-files files})

            :else
            (common/text-result answer)))))
    (common/error-result "Cannot resolve :scope (or :directory) to a directory")))
