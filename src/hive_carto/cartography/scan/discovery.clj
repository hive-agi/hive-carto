;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.discovery
  "L2 Collect (CPPB): pure file->ns dialect discovery for the scan pipeline.

   Turns LSP `var-defs` + caller-supplied candidate file seqs into the shared
   {by-file, file-ns, file-hashes, edn-fns} inputs across clj + cljel + edn
   dialects, carto-ignore filtered. Both scan roots share these builders; the
   only per-root difference is which candidate seqs they pass (fs-walk for a
   full scan, explicit files for an incremental rescan) and an optional
   file-set filter.

   Redef-sensitive IO — the path `remap`, `uri->path` (scan/file-uri->path),
   `content-hash` (scan/file-content-hash), and `ns-fn`
   (scan/cljel-file->ns) — is INJECTED so the scan facade's frozen vars stay
   the with-redefs point; this ns names none of them. No LSP / adapters / GPU /
   KG dependency; testable with plain vectors."
  (:require [hive-carto.cartography.config :as carto-config]
            [hive-shape.parse.edn :as parse-edn]
            [hive-dsl.result :as r]
            [hive-shape.fs.source-exts :as ext]
            [clojure.string :as str]
            [clojure.java.shell :as shell]
            [hive-spi.log.ports :as log]
            [hive-cache.core :as cache-core]
            [clojure.core.cache.wrapped :as cw]))

(defn clj-by-file
  "Group LSP `var-defs` by remapped on-disk path -> {path [var-def ...]}.
   `remap` and `uri->path` are injected. `file-set`, when non-nil, keeps only
   paths in the set (the incremental-rescan filter); nil keeps all.
   `exists-fn`, when supplied, rejects stale LSP paths before they enter the
   parser pool (deleted fixtures can remain in a sidecar dump briefly)."
  [{:keys [var-defs remap uri->path file-set exists-fn]}]
  (->> var-defs
       (group-by #(remap (uri->path (str (:file %)))))
       (filter (fn [[f _]] (or (nil? file-set) (contains? file-set f))))
       (filter (fn [[f _]] (and f (or (nil? exists-fn) (exists-fn f)))))
       (into {})))

(defn scope-file?
  "Pure scope-universe decision. `path` is relative to the scope root;
   `ignored` contains git-excluded relative paths, and `boundaries` contains
   relative directory paths that declare their own .git file or directory.
   A boundary owns its descendants, never the enclosing scope."
  [path ignored boundaries]
  (let [p (str/replace (str path) "\\" "/")]
    (and (not (contains? ignored p))
         (not-any? (fn [boundary]
                     (let [b (str/replace (str boundary) "\\" "/")]
                       (or (= p b) (str/starts-with? p (str b "/")))))
                   boundaries))))

(defn resident-hashes
  "Pure staleness projection: keep only hashes owned by the scope's universe.
   File eligibility is decided once by the same predicate as scan discovery."
  [hashes ignored boundaries root]
  (let [prefix (str (str/replace (str root) "\\" "/") "/")]
    (into {} (filter (fn [[path _]]
                       (and (str/starts-with? (str path) prefix)
                            (scope-file? (subs (str path) (count prefix)) ignored boundaries))))
          hashes)))

(defn resident-entries
  "Pure read projection: keep entries whose file path belongs to this scope;
   entries without a path (metadata) remain readable. `owned` is the set of
   absolute paths admitted by the Boundary collector."
  [entries owned file-of]
  (filterv (fn [entry]
             (if-let [path (file-of entry)]
               (contains? owned path)
               true))
           entries))

(defn foreign-paths
  "Pure universe projection, the complement of `scope-files` INSIDE the scope:
   the members of `paths` that lie under `root` but are absent from `owned`,
   the set the Boundary collector admitted. These are the files a scope's
   index may hold rows for that its universe no longer grants it: a nested
   worktree or repository (a `.git` boundary), a git-ignored tree, a removed
   checkout under an ignored directory.

   A path OUTSIDE `root` is never foreign here. This scope's universe cannot
   speak for it, so a row a read gathered through a scope bucket (a
   worktree's parent, an alias spelling) is never offered for retraction.
   Non-string members are dropped. Sorted and distinct, so a caller reports
   a stable set."
  [root paths owned]
  (let [r      (str/replace (str root) "\\" "/")
        prefix (if (str/ends-with? r "/") r (str r "/"))
        owned  (set owned)]
    (into []
          (comp (filter #(str/starts-with? (str/replace % "\\" "/") prefix))
                (remove owned)
                (distinct))
          (sort (filter string? paths)))))

(defn outside-root-paths
  "Pure. The members of `paths` that lie OUTSIDE `root` and, when `main-dir`
   is given (the scope is a linked worktree), outside that main checkout too.

   `foreign-paths` only judges paths under the root, so a row stamped with a
   path in ANOTHER checkout (a sibling worktree, an old clone) was never
   offered to any reap and stayed tracked forever. A scope can only own files
   under its own root, and a worktree additionally inherits its parent's
   rows, which live under the main checkout. Anything else is a leak.

   Non-string members are dropped; a nil `root` judges nothing. Sorted and
   distinct."
  [root main-dir paths]
  (if-not (string? root)
    []
    (let [prefix (fn [d] (let [s (str/replace (str d) "\\" "/")]
                           (if (str/ends-with? s "/") s (str s "/"))))
          under? (fn [d p] (let [p (str/replace p "\\" "/")
                                 d' (prefix d)]
                             (or (= (str p "/") d') (str/starts-with? p d'))))
          inside (fn [p] (or (under? root p)
                             (and (string? main-dir) (under? main-dir p))))]
      (into [] (comp (remove inside) (distinct))
            (sort (filter string? paths))))))

(defn- abs-norm
  "`p` as a normalized absolute Path."
  ^java.nio.file.Path [^String p]
  (.normalize (.toAbsolutePath (.toPath (java.io.File. p)))))

(defn- rel-of
  "The relative spelling of normalized Path `n` against `base`, or relativize
   when `n` does not sit under `bprefix`."
  [^java.nio.file.Path base ^String bprefix ^java.nio.file.Path n]
  (let [s (str n)]
    (if (.startsWith s bprefix)
      (subs s (count bprefix))
      (str (.relativize base n)))))

(defn- nul-fields
  "The fields of NUL-separated git `-z` output, as a set, blanks dropped. A
   single-character delimiter needs no pattern, so none is compiled."
  [s]
  (into #{}
        (remove str/blank?)
        (enumeration-seq (java.util.StringTokenizer. (str s) "\u0000"))))

(defn git-ignored
  "Boundary: git's ignore oracle over `rel-paths` (relative to `root`, all
   UNDER it). Result (ok #{rel-path ...}) when git answers: exit 0 (some
   ignored) and exit 1 (none ignored) are both answers. Anything else (a
   fatal 128, a root that is not a git repository, git absent) is
   (err :universe/oracle-unavailable {...}), never an empty set: an empty
   set would admit every ignored file."
  [root rel-paths]
  (if (empty? rel-paths)
    (r/ok #{})
    (let [{:keys [exit out err]}
          (r/rescue {:exit -1 :out "" :err "git could not be run"}
            (shell/sh "git" "-C" (str root) "check-ignore" "-z" "--stdin"
                      :in (str/join "\u0000" rel-paths)))]
      (case exit
        0 (r/ok (nul-fields out))
        1 (r/ok #{})
        (r/err :universe/oracle-unavailable
               {:root (str root) :exit exit :message (str/trim (str err))})))))

;; -----------------------------------------------------------------------------
;; Per-root ignore-verdict cache
;; -----------------------------------------------------------------------------
;;
;; Every masked read asked git's ignore oracle again (one `git check-ignore`
;; spawn per read, plus one per masked ns owner). A verdict for a relative
;; path depends only on files whose change a stat observes:
;;
;;   - the `.gitignore` of every directory from the repository top down to
;;     the path's own directory;
;;   - the repository's `HEAD`, `index` (a tracked file is never reported
;;     ignored), `info/exclude`, `config`, the `worktrees` dir, and the user's
;;     global excludes and config.
;;
;; The cache holds, per root, {:stamps {file [mtime-nanos size]} :verdicts
;; {rel ignored?}}. A path is answered from the cache only when every stamp
;; it depends on was recorded and still reads the same; any recorded stamp
;; that changed drops the root's whole entry. A path whose directories were
;; never recorded was never cached, so a new `.gitignore` in a fresh
;; directory cannot be missed. Only an oracle ANSWER is cached: an
;; `:universe/oracle-unavailable` error passes through and records nothing
;; (84ef916: the oracle fails closed). A root inside no git repository
;; bypasses the cache.

(def ^:private verdicts-per-root-cap
  "Verdicts one root may hold before its entry is started afresh."
  50000)

(defonce ^:private universe-cache
  (cache-core/bounded-cache {:max-entries 64}))

(defn clear-universe-cache!
  "Forget every cached ignore verdict. Returns nil."
  []
  (cw/seed universe-cache {})
  nil)

(def ^:dynamic *fs-probe*
  "When bound, a fn [tag file thunk] that observes one file system check and
   returns (thunk). nil runs the check directly."
  nil)

(defn- fs-check
  [tag ^java.io.File f thunk]
  (if-let [p *fs-probe*] (p tag f thunk) (thunk)))

(defn- file-stamp
  "[mtime-nanos size] of `f`, or nil when it does not exist. Never throws."
  [^java.io.File f]
  (r/rescue nil
    (let [p    (.toPath f)
          opts (make-array java.nio.file.LinkOption 0)]
      (when (fs-check :exists f (fn [] (java.nio.file.Files/exists p opts)))
        [(.to (java.nio.file.Files/getLastModifiedTime p opts)
              java.util.concurrent.TimeUnit/NANOSECONDS)
         (java.nio.file.Files/size p)]))))

(defn- git-layout
  "{:top repo-top :git-dir dir :common-dir dir} of the repository `root` lies
   in (a `.git` directory, or a worktree's `gitdir:` file), or nil."
  [root]
  (r/rescue nil
    (loop [^java.io.File dir (.getCanonicalFile (java.io.File. (str root)))]
      (when dir
        (let [dot (java.io.File. dir ".git")]
          (cond
            (.isDirectory dot)
            {:top dir :git-dir dot :common-dir dot}

            (.isFile dot)
            (let [line (str/trim (slurp dot))
                  gd   (when (str/starts-with? line "gitdir:")
                         (let [f (java.io.File. (str/trim (subs line 7)))]
                           (if (.isAbsolute f) f (java.io.File. dir (str f)))))
                  cd   (when gd
                         (let [c (java.io.File. ^java.io.File gd "commondir")]
                           (if (.isFile c)
                             (let [f (java.io.File. (str/trim (slurp c)))]
                               (if (.isAbsolute f) f (java.io.File. ^java.io.File gd (str f))))
                             gd)))]
              (when gd {:top dir :git-dir gd :common-dir cd}))

            :else (recur (.getParentFile dir))))))))

(defn- global-stamp-files
  "The files every verdict under `root` depends on, for `layout`: the git
   dir's state files and the `.gitignore` of root and each directory above it
   up to the repository top."
  [root {:keys [^java.io.File top git-dir common-dir]}]
  (let [home  (System/getProperty "user.home")
        xdg   (or (System/getenv "XDG_CONFIG_HOME") (str home "/.config"))
        stop  (.getParentFile top)
        above (loop [^java.io.File d (.getCanonicalFile (java.io.File. (str root))) acc []]
                (if (or (nil? d) (= d stop))
                  acc
                  (recur (.getParentFile d) (conj acc (java.io.File. d ".gitignore")))))]
    (into [(java.io.File. ^java.io.File git-dir "HEAD")
           (java.io.File. ^java.io.File git-dir "index")
           (java.io.File. ^java.io.File common-dir "info/exclude")
           (java.io.File. ^java.io.File common-dir "config")
           (java.io.File. ^java.io.File common-dir "worktrees")
           (java.io.File. (str xdg "/git/ignore"))
           (java.io.File. (str home "/.gitconfig"))]
          above)))

(defn- dir-prefixes
  "The distinct relative directory prefixes (`a/`, `a/b/`) of `rel-paths`.
   Trailing slashes are not a segment of their own; root's own directory is
   a global stamp and never a prefix."
  [rel-paths]
  (persistent!
   (reduce (fn [acc ^String rel]
             (let [n (.length rel)
                   l (loop [i n]
                       (if (and (pos? i) (= \/ (.charAt rel (dec i))))
                         (recur (dec i))
                         i))]
               (loop [i (.indexOf rel "/") acc acc]
                 (if (or (neg? i) (>= i l))
                   acc
                   (recur (.indexOf rel "/" (inc i))
                          (conj! acc (subs rel 0 (inc i))))))))
           (transient #{}) rel-paths)))

(defn cached-git-ignored
  "`git-ignored`, answered from the per-root verdict cache where every stamp a
   path depends on is unchanged; the oracle is asked ONCE, for the paths the
   cache cannot answer. Same Result contract as `git-ignored`; an oracle error
   is returned and nothing is cached.

   opts (injectable for tests): `:oracle-fn` (root rel-paths) -> Result
   (default `git-ignored`), `:cache` a bounded-cache atom (default the
   process cache)."
  ([root rel-paths] (cached-git-ignored root rel-paths nil))
  ([root rel-paths {:keys [oracle-fn cache] :or {oracle-fn git-ignored}}]
   (let [cache  (or cache universe-cache)
         layout (when (seq rel-paths) (git-layout root))]
     (if (nil? layout)
       (oracle-fn root rel-paths)
       (let [k       (str root)
             globals (map #(.getPath ^java.io.File %) (global-stamp-files root layout))
             needed  (into (set globals)
                           (map (fn [p] (str k "/" p ".gitignore")))
                           (dir-prefixes rel-paths))
             now     (into {} (map (fn [f] [f (file-stamp (java.io.File. ^String f))])) needed)
             entry   (cw/lookup cache k)
             entry   (when (and entry
                                (every? (fn [[f s]] (or (not (contains? (:stamps entry) f))
                                                        (= s (get-in entry [:stamps f]))))
                                        now))
                       entry)
             known   (:verdicts entry {})
             misses  (into [] (comp (remove #(contains? known %)) (distinct)) rel-paths)
             answer  (if (seq misses) (oracle-fn root misses) (r/ok #{}))]
         (if (r/err? answer)
           answer
           (let [ignored  (:ok answer)
                 fresh    (into {} (map (fn [rel] [rel (contains? ignored rel)])) misses)
                 verdicts (merge (if (> (+ (count known) (count fresh)) verdicts-per-root-cap)
                                   {} known)
                                 fresh)]
             (when (or (seq misses) (nil? entry))
               (cw/miss cache k {:stamps   (merge (:stamps entry) now)
                                 :verdicts verdicts}))
             (r/ok (into #{} (filter #(get verdicts %)) rel-paths)))))))))

(defn- boundary-walk
  "The boundaries from directory File `dir` up to `base`, each directory
   memoized by its path string."
  [^java.nio.file.Path base ^String bprefix ^java.util.HashMap memo ^java.io.File dir]
  (cond
    (nil? dir) #{}
    (= (.toPath dir) base) #{}
    :else
    (let [k (.getPath dir)]
      (if-let [hit (.get memo k)]
        hit
        (let [up  (boundary-walk base bprefix memo (.getParentFile dir))
              dot (java.io.File. dir ".git")
              res (if (fs-check :exists dot (fn [] (.exists dot)))
                    (conj up (rel-of base bprefix (abs-norm (.getAbsolutePath dir))))
                    up)]
          (.put memo k res)
          res)))))

(defn- boundary-dirs
  "The relative paths (against `base`) of every `.git` boundary above the
   candidates in `cand-paths`, each directory visited once."
  [^java.nio.file.Path base ^String bprefix cand-paths]
  (let [memo (java.util.HashMap.)]
    (persistent!
     (reduce (fn [acc ^String p]
               (reduce conj! acc
                       (boundary-walk base bprefix memo
                                      (.getParentFile (java.io.File. p)))))
             (transient #{}) cand-paths))))

(defn scope-files
  "Boundary collector: filter absolute candidate paths under root by git ignore
   rules and nested .git boundaries. Candidates OUTSIDE the root are dropped
   BEFORE the oracle runs, so one stray path can never make git fail and the
   mask fail open. An oracle that cannot answer THROWS
   (ex-data {:error :universe/oracle-unavailable}): every caller already
   decides explicitly what an undecided universe means (a read degrades
   unmasked, a reap reaps nothing), and none may read it as 'nothing is
   ignored'. Missing paths remain candidates only if still within the scope
   root, so a removed nested worktree cannot masquerade as a deleted parent
   file.

   Path interop is type-hinted: an untyped `.startsWith` (overloaded on Path
   and String) went through clojure.lang.Reflector on every candidate, whose
   NoSuchMethodException stack fills were 17% of a masked read's CPU."
  [root paths]
  (let [^java.nio.file.Path base (abs-norm (str root))
        bs      (str base)
        bprefix (if (str/ends-with? bs "/") bs (str bs "/"))
        cands   (into []
                      (comp (filter string?)
                            (keep (fn [^String p]
                                    (let [^java.nio.file.Path n (abs-norm p)]
                                      (when (and (.startsWith n base) (not= n base))
                                        [p (rel-of base bprefix n)])))))
                      paths)
        result  (cached-git-ignored root (mapv second cands))
        _       (when (r/err? result)
                  (throw (ex-info "scope universe undecidable: git's ignore oracle did not answer"
                                  result)))
        excluded   (:ok result)
        boundaries (boundary-dirs base bprefix (mapv first cands))]
    (into #{}
          (keep (fn [[p rel]] (when (scope-file? rel excluded boundaries) p)))
          cands)))

(defn scope-files-or-unmasked
  "`scope-files`, degraded EXPLICITLY when git's ignore oracle cannot answer:
   every candidate under the root is admitted and a warning names the root.
   For the callers whose safe direction is 'admit': scan discovery (index as
   before the universe existed) and staleness (an admitted file is never
   reported foreign, so a sync reaps nothing on an undecided universe). Never
   for a reap's own decision, which must see the failure."
  [root paths]
  (try
    (scope-files root paths)
    (catch clojure.lang.ExceptionInfo e
      (if (= :universe/oracle-unavailable (:error (ex-data e)))
        (let [base (.normalize (.toAbsolutePath (.toPath (java.io.File. ^String root))))]
          (log/warn "carto/scope-universe: git's ignore oracle did not answer for" root
                    "- universe unmasked for this operation" (ex-data e))
          (into #{} (filter #(and (string? %)
                                  (.startsWith (.normalize (.toAbsolutePath (.toPath (java.io.File. ^String %)))) base)))
                paths))
        (throw e)))))

(defn by-file->file-ns
  "Project {path [var-def ...]} -> {path ns-string} via the first var-def's :ns."
  [by-file]
  (->> by-file
       (map (fn [[f vds]] [f (str (:ns (first vds)))]))
       (into {})))

(defn reject-ignored
  "Remove entries the scope universe excludes, or that match the project's
   .hive-project.edn :carto :ignore list. Returns the filtered {path ns} map.

   The universe (`scope-files`: git exclusions and nested checkouts) judges
   only paths UNDER `project-dir`. A path outside the root (an out-of-root
   index root, or a file a caller named explicitly) is outside its
   jurisdiction and is kept, subject to :carto :ignore alone."
  [project-dir file-ns]
  (let [ignore?  (carto-config/ignore-pred project-dir)
        base     (.normalize (.toAbsolutePath (.toPath (java.io.File. ^String project-dir))))
        under?   (fn [f] (.startsWith (.normalize (.toAbsolutePath (.toPath (java.io.File. ^String f)))) base))
        in-root  (filter under? (keys file-ns))
        owned    (scope-files-or-unmasked project-dir in-root)]
    (into {} (filter (fn [[f _]]
                       (and (or (not (under? f)) (contains? owned f))
                            (not (ignore? (carto-config/project-rel-path project-dir f))))))
          file-ns)))

(defn discover-fs-walked
  "Build {path ns-string} from `candidates` (abs paths whose extension is in
   `hive-shape.fs.source-exts/fs-walked-source-exts` — the tracked code
   dialects no analyzer surfaces), skipping any already in `existing-file-ns`
   and any whose injected `ns-fn` yields nil. clojure-lsp surfaces none
   of these dialects, so the caller fs-walks (full scan) or filters its
   explicit files (incremental) to supply candidates."
  [{:keys [candidates existing-file-ns ns-fn]}]
  (->> candidates
       (remove (or existing-file-ns (constantly false)))
       (keep (fn [f] (when-let [nsn (ns-fn f)] [f nsn])))
       (into {})))

(defn discover-missed-clj
  "Build {path ns-string} for candidate ANALYZER-surfaced paths ABSENT from
   `existing-file-ns` — files a cache-lagged LSP sidecar dropped from var-defs
   (externally created: git pull, raw editor). Injected `exists-fn` guards
   deleted paths; `clj-ns-fn` derives the ns off disk. Candidates yielding a
   nil ns are skipped.

   Eligibility reads `source-exts/lsp-source-exts` — the registry's own
   projection — because this backstop and the fs-walk tier partition the
   tracked code dialects between them: a path neither claims is indexed by
   nothing."
  [{:keys [candidates existing-file-ns exists-fn clj-ns-fn]}]
  (->> candidates
       (filter ext/lsp-source-ext?)
       (remove (or existing-file-ns (constantly false)))
       (filter (or exists-fn (constantly true)))
       (keep (fn [f] (when-let [nsn (clj-ns-fn f)] [f nsn])))
       (into {})))

(defn discover-edn
  "Build {edn-path ns-string} from `candidates`, skipping `existing-file-ns`
   and every candidate outside the scope universe (`scope-files`: git
   exclusions and nested checkouts), whichever path supplied it.
   When `byte-cap?` is true (incremental path — candidates are the caller's
   explicit files) apply the .lsp/config.edn hard-skip, :carto :ignore,
   .isFile, and the edn-max-bytes cap so a node can't flip-flop between an
   incremental rescan and a full scan; when false (full path) the caller's
   -list-edn-files already pre-applied those."
  [{:keys [candidates existing-file-ns project-dir byte-cap?]}]
  (let [ignore? (carto-config/ignore-pred project-dir)
        edn-max (carto-config/edn-max-bytes)
        base (scope-files-or-unmasked project-dir (remove (or existing-file-ns (constantly false)) candidates))
        capped (if byte-cap?
                 (->> base
                      (filter parse-edn/edn-path?)
                      (remove carto-config/vendored-edn?)
                      (remove (fn [f] (ignore? (carto-config/project-rel-path project-dir f))))
                      (filter (fn [f] (let [jf (java.io.File. ^String f)]
                                        (and (.isFile jf) (<= (.length jf) (long edn-max)))))))
                 base)]
    (->> capped
         (keep (fn [f] (when-let [nsn (parse-edn/edn-file->ns f project-dir)] [f nsn])))
         (into {}))))

(defn edn-trees
  "Per-file slurp + parse each [file ns-name] in `edn-fns` into
   {:ns-name :containment :refs} for edge/collect-edn-edges. Per-file rescue so
   one malformed .edn never zeros the batch."
  [edn-fns]
  (keep (fn [[f nsn]]
          (r/rescue nil
            (let [{:keys [containment refs]} (parse-edn/parse-edn-tree (slurp f))]
              {:ns-name nsn :containment containment :refs refs})))
        edn-fns))

(defn file-hashes-for
  "Build {path sha} over `files` via the injected `content-hash` fn, dropping
   files whose hash can't be computed."
  [{:keys [files content-hash]}]
  (->> files
       (keep (fn [f] (when-let [h (content-hash f)] [f h])))
       (into {})))
