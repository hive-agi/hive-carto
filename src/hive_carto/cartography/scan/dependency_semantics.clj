(ns hive-carto.cartography.scan.dependency-semantics
  "Indexes dependency call surfaces exported through clj-kondo config.

   Dependency sources need not be present on Hive's own JVM classpath. A
   consumer's `.clj-kondo/imports` directory is the portable, already-resolved
   semantic surface copied from its dependencies. Local config is read last so
   project overrides win, matching clj-kondo's precedence."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-carto.structural :as structural]
            [hive-spi.log.ports :as log]
            [hive-shape.fs.source-exts :as ext]
            [clojure.core.cache.wrapped :as cw]
            [hive-cache.core :as hcache]
            [malli.core :as m]))

(def ^:private source-extensions ext/clojure-source-exts)
(def ^:private max-source-bytes (* 2 1024 1024))
(def ^:private classpath-timeout-seconds 20)
(def ^:private macro-cache-max-files
  "How many dependency jars / source files keep their macro entries in
   memory. One slot per file path; an edited file replaces its own slot."
  512)

(defonce ^:private macro-entry-cache
  (hcache/bounded-cache {:max-entries macro-cache-max-files}))

(def ^:private classpath-cache-max-projects
  "How many target projects keep their resolved `clojure -Spath` classpath.
   One slot per canonical project path, stamped by deps.edn content hash."
  64)

(defonce ^:private classpath-cache
  (hcache/bounded-cache {:max-entries classpath-cache-max-projects}))

(def ^:private semantic-paths
  [{:path [:lint-as]             :kind :lint-as}
   {:path [:hooks :analyze-call] :kind :analyze-call}
   {:path [:hooks :macroexpand]  :kind :macroexpand}
   {:path [:config-in-call]      :kind :config-in-call}])

(defn- qualified-head
  [x]
  (let [s (cond
            (symbol? x) x
            (string? x) (symbol x)
            :else nil)]
    (when (and s (namespace s) (not (str/blank? (name s))))
      s)))

(defn- semantic-content
  [head kind semantics]
  (str "(dependency-call " head "\n"
       "  {:source :clj-kondo/" (name kind) "\n"
       "   :semantics " (pr-str semantics) "})"))

(defn- mapping->entry
  [config-file kind head semantics]
  (when-let [head (qualified-head head)]
    (let [qn         (str head)
          ns-name    (namespace head)
          short-name (name head)]
      [qn {:type "snippet"
           :content (semantic-content head kind semantics)
           :tags ["carto"
                  "analysis:clj-kondo"
                  "source:semantic"
                  "dependency-semantics"
                  (str "semantics:" (name kind))
                  (str "ns:" ns-name)
                  "form:dependency-call"
                  "vis:public"
                  (str "qn:" qn)
                  (str "name:" short-name)
                  (str "file:" config-file)
                  "line:1"]
           :duration "long"}])))

(defn config->entries
  "Project one parsed clj-kondo config into qn-keyed semantic snippets."
  [config-file config]
  (reduce
   (fn [entries {:keys [path kind]}]
     (reduce-kv
      (fn [acc head semantics]
        (if-let [[qn entry] (mapping->entry config-file kind head semantics)]
          (assoc acc qn entry)
          acc))
      entries
      (or (get-in config path) {})))
   {}
   semantic-paths))

(defn config-files
  "Dependency-import configs followed by local config (override order)."
  [project-dir]
  (let [kondo-dir   (java.io.File. (str project-dir) ".clj-kondo")
        imports-dir (java.io.File. kondo-dir "imports")
        local-file  (java.io.File. kondo-dir "config.edn")
        imported    (if (.isDirectory imports-dir)
                      (->> (file-seq imports-dir)
                           (filter #(.isFile ^java.io.File %))
                           (filter #(= "config.edn" (.getName ^java.io.File %)))
                           (map #(.getAbsolutePath ^java.io.File %))
                           sort)
                      [])]
    (cond-> (vec imported)
      (.isFile local-file) (conj (.getAbsolutePath local-file)))))

(defn read-config
  "Parsed clj-kondo config map for `config-file`, or nil when unreadable."
  [config-file]
  (try
    (edn/read-string (slurp config-file))
    (catch Exception e
      (log/debug e "Skipping unreadable clj-kondo config" config-file)
      nil)))

(defn project->entries
  "Discover all qname-bearing dependency semantics for a project directory.

   Malformed configs degrade independently; source scanning must still run."
  [project-dir]
  (reduce
   (fn [entries config-file]
     (if-let [config (read-config config-file)]
       (merge entries (config->entries config-file config))
       entries))
   {}
   (config-files project-dir)))

(defn- extension
  [path]
  (some #(when (str/ends-with? (str path) %) %) source-extensions))

(defn- macro-entry
  [ns-name form provenance]
  (let [form-name (:name form)
        qn        (str ns-name "/" form-name)
        line      (or (:line form) 1)
        file      (:file provenance)]
    [qn {:type "snippet"
         :content (:body-str form)
         :tags (cond-> ["carto"
                        "analysis:dependency-source"
                        "source:semantic"
                        "source:dependency"
                        "dependency-macro"
                        (str "ns:" ns-name)
                        "form:defmacro"
                        (str "vis:" (if (:private? form) "private" "public"))
                        (str "qn:" qn)
                        (str "name:" form-name)
                        (str "line:" line)]
                 file (conj (str "file:" file))
                 (:archive provenance) (conj (str "archive:" (:archive provenance)))
                 (:entry provenance) (conj (str "archive-entry:" (:entry provenance))))
         :duration "long"}]))

(def ^:private defmacro-token
  "A `defmacro` call head: an opening paren, optional whitespace, an optional
   namespace or alias qualifier (`clojure.core/`, `core/`), the symbol
   `defmacro`, then whitespace, a comma, a closing paren or end of text.
   Prose mentions (`use defmacro`), keywords (`:defmacro`) and longer names
   (`defmacro-x`) do not match."
  #"\(\s*(?:[^\s,()\[\]{}\"]+/)?defmacro(?=[\s,)]|$)")

(defn may-define-macro?
  "Cheap lexical prefilter: can SOURCE hold a defmacro form? True when the
   text contains a `defmacro` call head (see `defmacro-token`). False skips
   the rewrite-clj outline entirely; true may still yield no macros (the
   head sits in a comment or a string), which the outline then decides."
  [source]
  (boolean (and (string? source)
                (str/includes? source "defmacro")
                (re-find defmacro-token source))))

(defn source->macro-entries
  "Parse one dependency source string into exact-body defmacro snippets."
  [source provenance]
  ;; Most dependency files define no macros. Avoid a full rewrite-clj parse
  ;; unless the source lexically holds a defmacro call head.
  (if-not (may-define-macro? source)
    {}
    (let [{:keys [ns forms]} (structural/outline {:source source})]
      (if (str/blank? ns)
        {}
        (into {}
              (comp (filter #(= :defmacro (:type %)))
                    (filter #(and (string? (:name %))
                                  (string? (:body-str %))))
                    (map #(macro-entry ns % provenance)))
              forms)))))

(defn fresh-entries
  "The entries a cache SLOT holds for a file, when the slot was filled from
   the same STAMP ([mtime length]) the file carries now; nil otherwise.
   An empty entries map is a real answer (a file with no macros) and is
   returned as such."
  [slot stamp]
  (when (and (map? slot) (= stamp (:stamp slot)))
    (:entries slot)))

(defn cached-entries-in
  "Answer COMPUTE's entries for FILE through CACHE, a bounded
   clojure.core.cache.wrapped atom. The cache is keyed by absolute path and
   the slot remembers the [mtime length] stamp it was filled from, so an
   edited file REPLACES its own slot instead of leaving the stale version
   behind, and the LRU bound caps how many files are retained at all."
  [cache ^java.io.File file compute]
  (let [path  (.getAbsolutePath file)
        stamp [(.lastModified file) (.length file)]
        hit   (fresh-entries (cw/lookup cache path) stamp)]
    (if (some? hit)
      hit
      (let [entries (compute)]
        (cw/miss cache path {:stamp stamp :entries entries})
        entries))))

(def ^:private outline-pool-size
  "Worker bound for the macro outline: one core is left to the caller."
  (max 1 (dec (.availableProcessors (Runtime/getRuntime)))))

(def ^:private outline-deadline-ms
  "Wall budget for one classpath's macro outline. Work still running at the
   deadline is cancelled; its files contribute nothing and are NOT cached,
   so the next scan retries them."
  120000)

(def ^:private disk-slot-max-files
  "How many per-jar macro slots persist on disk. Least recently used go first."
  512)

(def ^:private disk-slot-version
  "Bumped whenever the macro-entry shape changes, so old slots stop matching."
  "v1")

(defn run-bounded
  "Apply F to every item of XS over at most POOL-SIZE daemon threads and
   answer the results as a vector in XS order. An item whose F throws answers
   ::failed; one not finished by DEADLINE-NS (a System/nanoTime instant)
   answers ::timeout and is cancelled. The pool is shut down before return,
   so no worker outlives the call."
  [pool-size deadline-ns f xs]
  (let [xs (vec xs)]
    (if (empty? xs)
      []
      (let [n       (max 1 (min (long pool-size) (count xs)))
            counter (java.util.concurrent.atomic.AtomicLong.)
            factory (reify java.util.concurrent.ThreadFactory
                      (newThread [_ r]
                        (doto (Thread. ^Runnable r (str "carto-macro-outline-" (.incrementAndGet counter)))
                          (.setDaemon true))))
            pool    (java.util.concurrent.Executors/newFixedThreadPool (int n) factory)]
        (try
          (let [futs (mapv (fn [x] (.submit pool ^java.util.concurrent.Callable (fn [] (f x)))) xs)]
            (mapv (fn [^java.util.concurrent.Future fut]
                    (try
                      (.get fut (max 0 (- (long deadline-ns) (System/nanoTime)))
                            java.util.concurrent.TimeUnit/NANOSECONDS)
                      (catch java.util.concurrent.TimeoutException _
                        (.cancel fut true)
                        ::timeout)
                      (catch java.util.concurrent.CancellationException _
                        ::timeout)
                      (catch java.util.concurrent.ExecutionException e
                        (log/debug (.getCause e) "Dependency macro work failed")
                        ::failed)))
                  futs))
          (finally
            (.shutdownNow pool)))))))

(defn slots-to-prune
  "Names of the disk slots to delete so at most MAX-FILES remain, least
   recently used first. SLOTS is a seq of [name last-modified-ms]; ties break
   by name so the answer is deterministic."
  [slots max-files]
  (let [excess (- (count slots) (long max-files))]
    (if (pos? excess)
      (set (map first (take excess (sort-by (juxt second first) slots))))
      #{})))

(defn default-disk-slot-dir
  "Where per-jar macro slots persist: the hive.carto.dep-macro-cache-dir
   system property, else ~/.cache/hive-carto/dep-macros."
  []
  (io/file (or (System/getProperty "hive.carto.dep-macro-cache-dir")
               (str (System/getProperty "user.home") "/.cache/hive-carto/dep-macros"))))

(defn jar-slot-key
  "Disk slot name for JAR: SHA-256 of the slot version, absolute path, size
   and mtime. Jars are immutable, so a rebuilt jar lands in a new slot."
  [^java.io.File jar]
  (let [md (java.security.MessageDigest/getInstance "SHA-256")
        id (str disk-slot-version "|" (.getAbsolutePath jar) "|" (.length jar) "|" (.lastModified jar))]
    (->> (.digest md (.getBytes id "UTF-8"))
         (map #(format "%02x" (bit-and 0xff (long %))))
         (apply str))))

(defn read-disk-slot
  "Persisted macro entries for JAR under DIR, or nil when absent, unreadable
   or filed for another jar. A hit refreshes the slot's mtime (disk LRU)."
  [dir ^java.io.File jar]
  (when dir
    (let [f (io/file dir (str (jar-slot-key jar) ".edn"))]
      (when (.isFile f)
        (try
          (let [slot (edn/read-string (slurp f))]
            (when (and (map? slot)
                       (= (.getAbsolutePath jar) (:jar slot))
                       (map? (:entries slot)))
              (.setLastModified f (System/currentTimeMillis))
              (:entries slot)))
          (catch Exception e
            (log/debug e "Skipping unreadable macro slot" (str f))
            nil))))))

(defn write-disk-slot!
  "Persist JAR's macro ENTRIES under DIR (atomic rename), then prune DIR to
   `disk-slot-max-files`. Any failure only logs: the disk tier is a cache."
  [dir ^java.io.File jar entries]
  (when dir
    (try
      (let [d   (doto (io/file dir) (.mkdirs))
            f   (io/file d (str (jar-slot-key jar) ".edn"))
            tmp (io/file d (str (.getName f) "." (System/nanoTime) ".tmp"))]
        (binding [*print-length* nil *print-level* nil *print-meta* false]
          (spit tmp (pr-str {:jar (.getAbsolutePath jar) :entries entries})))
        (java.nio.file.Files/move (.toPath tmp) (.toPath f)
                                  (into-array java.nio.file.CopyOption
                                              [java.nio.file.StandardCopyOption/REPLACE_EXISTING
                                               java.nio.file.StandardCopyOption/ATOMIC_MOVE]))
        (let [files  (filter #(and (.isFile ^java.io.File %)
                                   (str/ends-with? (.getName ^java.io.File %) ".edn"))
                             (.listFiles d))
              doomed (slots-to-prune (map (fn [^java.io.File x] [(.getName x) (.lastModified x)]) files)
                                     disk-slot-max-files)]
          (doseq [^java.io.File x files :when (doomed (.getName x))]
            (.delete x))))
      (catch Exception e
        (log/debug e "Macro slot not persisted" (.getAbsolutePath jar))
        nil))))

(defn- classpath-units
  "Ordered work units for a classpath: one per dependency jar, one per
   eligible source file under an external source root. Project-owned roots
   are excluded: the structural project scan is authoritative for those."
  [project-dir classpath-entries]
  (let [project-root   (.getCanonicalPath (java.io.File. (str project-dir)))
        project-prefix (str project-root java.io.File/separator)]
    (into []
          (mapcat
           (fn [classpath-entry]
             (let [file (java.io.File. (str classpath-entry))
                   file (if (.isAbsolute file)
                          file
                          (java.io.File. project-root (str classpath-entry)))
                   canonical (try (.getCanonicalPath file)
                                  (catch Exception _ (.getAbsolutePath file)))
                   project-owned? (or (= canonical project-root)
                                      (str/starts-with? canonical project-prefix))]
               (cond
                 project-owned? []
                 (and (.isFile file) (str/ends-with? canonical ".jar"))
                 [{:kind :jar :file file}]
                 (.isDirectory file)
                 (for [^java.io.File f (file-seq file)
                       :when (and (.isFile f)
                                  (extension (.getName f))
                                  (<= (.length f) max-source-bytes))]
                   {:kind :source :file f})
                 :else []))))
          classpath-entries)))

(defn- jar-tasks
  "Outline tasks for every macro-bearing source entry of JAR-FILE, in jar
   order. Reading is cheap; the outline is what the pool parallelises."
  [^java.io.File jar-file]
  (try
    (with-open [jar (java.util.jar.JarFile. jar-file)]
      {:tasks
       (into []
             (keep
              (fn [^java.util.jar.JarEntry jar-entry]
                (let [entry-name (.getName jar-entry)
                      size       (.getSize jar-entry)]
                  (when (and (not (.isDirectory jar-entry))
                             (extension entry-name)
                             (<= 0 size max-source-bytes))
                    (try
                      (let [source (with-open [reader (io/reader (.getInputStream jar jar-entry))]
                                     (slurp reader))]
                        (when (may-define-macro? source)
                          {:source source
                           :provenance {:archive (.getAbsolutePath jar-file)
                                        :entry entry-name}}))
                      (catch Exception e
                        (log/debug e "Skipping unreadable dependency jar entry"
                                   (.getAbsolutePath jar-file) entry-name)
                        nil))))))
             (enumeration-seq (.entries jar)))})
    (catch Exception e
      (log/debug e "Skipping unreadable dependency jar" (.getAbsolutePath jar-file))
      {:tasks [] :persist? false})))

(defn- plan-unit
  "Resolve one unit from the memory cache, then (jars only) the disk slot;
   on a miss answer the outline tasks it still needs. The stamp is taken
   here, before any read, so a file edited mid-scan is never mis-stamped."
  [cache disk-dir {:keys [kind ^java.io.File file]}]
  (let [stamp [(.lastModified file) (.length file)]
        path  (.getAbsolutePath file)
        hit   (fresh-entries (cw/lookup cache path) stamp)]
    (cond
      (some? hit) {:entries hit}

      (= :source kind)
      (assoc (try
               (let [source (slurp file)]
                 {:tasks (if (may-define-macro? source)
                           [{:source source :provenance {:file path}}]
                           [])})
               (catch Exception e
                 (log/debug e "Skipping unreadable dependency source" path)
                 {:tasks []}))
             :stamp stamp)

      :else
      (if-let [persisted (read-disk-slot disk-dir file)]
        (do (cw/miss cache path {:stamp stamp :entries persisted})
            {:entries persisted})
        (assoc (jar-tasks file) :stamp stamp)))))

(defn- outline-task
  [{:keys [source provenance]}]
  (try
    (source->macro-entries source provenance)
    (catch Exception e
      (log/debug e "Skipping unparseable dependency source" provenance)
      {})))

(defn classpath->macro-entries
  "Index exact defmacro bodies from dependency jars and external source roots.

   Project-owned classpath roots are excluded: the structural project scan is
   authoritative for those forms. Earlier classpath entries win duplicates.

   Work runs over a bounded pool (`outline-pool-size`) in two phases: plan
   each unit (cache hit, disk slot, or read + prefilter), then outline the
   macro-bearing sources. Results are merged in classpath order, so the
   answer is the sequential one. A unit with work cut by the deadline
   contributes what finished and is not cached. OPTS (tests, tuning):
   :cache, :pool-size, :deadline-ms, :disk-dir (nil disables the disk tier)."
  ([project-dir classpath-entries]
   (classpath->macro-entries project-dir classpath-entries {}))
  ([project-dir classpath-entries opts]
   (let [cache     (get opts :cache macro-entry-cache)
         pool-size (get opts :pool-size outline-pool-size)
         disk-dir  (if (contains? opts :disk-dir) (:disk-dir opts) (default-disk-slot-dir))
         deadline  (+ (System/nanoTime)
                      (* 1000000 (long (get opts :deadline-ms outline-deadline-ms))))
         units     (classpath-units project-dir classpath-entries)
         plans     (run-bounded pool-size deadline #(plan-unit cache disk-dir %) units)
         tasks     (into []
                         (comp (map-indexed (fn [i plan]
                                              (when (map? plan)
                                                (map (fn [t] [i t]) (:tasks plan)))))
                               cat)
                         plans)
         outlined  (run-bounded pool-size deadline #(outline-task (second %)) tasks)
         by-unit   (reduce (fn [acc [[i _] result]] (update acc i (fnil conj []) result))
                           {}
                           (map vector tasks outlined))
         earlier-wins (fn [ms] (reduce (fn [acc m] (merge m acc)) {} ms))]
     (earlier-wins
      (map-indexed
       (fn [i plan]
         (cond
           (not (map? plan)) {}
           (contains? plan :entries) (:entries plan)
           :else
           (let [results   (get by-unit i [])
                 complete? (every? map? results)
                 entries   (earlier-wins (filter map? results))
                 {:keys [kind ^java.io.File file]} (nth units i)]
             (when complete?
               (cw/miss cache (.getAbsolutePath file) {:stamp (:stamp plan) :entries entries})
               (when (and (= :jar kind) (not (false? (:persist? plan))))
                 (write-disk-slot! disk-dir file entries)))
             entries)))
       plans)))))

(defn- spawn-classpath
  "Run `clojure -Spath` in PROJECT-DIR without loading its dependencies into
   Hive. Vector of classpath entries; timeout/failure degrades to []."
  [project-dir]
  (let [project-file (java.io.File. (str project-dir))]
    (if-not (.isDirectory project-file)
      []
      (try
        (let [cache-dir (doto (java.io.File.
                               (System/getProperty "java.io.tmpdir")
                               "hive-carto-clojure-cache")
                          (.mkdirs))
              pb      (doto (ProcessBuilder. ^java.util.List ["clojure" "-Spath"])
                        (.directory project-file))
              _       (.put (.environment pb) "CLJ_CACHE" (.getAbsolutePath cache-dir))
              process (.start pb)
              output* (promise)
              error*  (promise)
              _stdout-reader (doto (Thread.
                                    ^Runnable
                                    (fn []
                                      (deliver output*
                                               (try (slurp (.getInputStream process))
                                                    (catch Exception _ "")))))
                               (.setName "carto-dependency-classpath-stdout")
                               (.setDaemon true)
                               (.start))
              _stderr-reader (doto (Thread.
                                    ^Runnable
                                    (fn []
                                      (deliver error*
                                               (try (slurp (.getErrorStream process))
                                                    (catch Exception _ "")))))
                               (.setName "carto-dependency-classpath-stderr")
                               (.setDaemon true)
                               (.start))
              done?   (.waitFor process classpath-timeout-seconds
                                java.util.concurrent.TimeUnit/SECONDS)
              _       (when-not done? (.destroyForcibly process))
              output  (deref output* 1000 "")
              error-output (deref error* 1000 "")]
          (if (and done? (zero? (.exitValue process)))
            (->> (str/split output
                            (re-pattern (java.util.regex.Pattern/quote
                                         java.io.File/pathSeparator)))
                 (remove str/blank?)
                 vec)
            (do
              (log/debug "Dependency classpath resolution failed"
                         {:project-dir project-dir
                          :timeout? (not done?)
                          :output error-output})
              [])))
        (catch Exception e
          (log/debug e "Dependency classpath resolution failed" project-dir)
          [])))))

(defn deps-stamp
  "SHA-256 hex of PROJECT-DIR's deps.edn content, or nil when there is no
   readable deps.edn. The stamp a cached classpath was resolved from."
  [project-dir]
  (let [f (java.io.File. (str project-dir) "deps.edn")]
    (when (.isFile f)
      (try
        (let [md (java.security.MessageDigest/getInstance "SHA-256")]
          (->> (.digest md (java.nio.file.Files/readAllBytes (.toPath f)))
               (map #(format "%02x" (bit-and 0xff (long %))))
               (apply str)))
        (catch Exception e
          (log/debug e "Unreadable deps.edn; classpath left uncached" (str f))
          nil)))))

(defn classpath-slot
  "The cache slot to store for a classpath CP resolved under deps STAMP, or
   nil when it must NOT be cached: no stamp (no readable deps.edn) or an
   empty classpath (the subprocess failed or timed out, so the next scan
   must retry it rather than replay the failure)."
  [stamp cp]
  (when (and (string? stamp) (sequential? cp) (seq cp))
    {:stamp stamp :entries (vec cp)}))

(defn cached-classpath-in
  "Answer RESOLVE's classpath for PROJECT-DIR through CACHE, a bounded
   clojure.core.cache.wrapped atom keyed by canonical project path. The slot
   remembers the deps.edn content hash it was resolved from, so an edited
   deps.edn replaces its own slot. What is stored is decided by
   `classpath-slot`."
  [cache project-dir resolve]
  (let [stamp (deps-stamp project-dir)
        path  (try (.getCanonicalPath (java.io.File. (str project-dir)))
                   (catch Exception _ (str project-dir)))
        hit   (when stamp (fresh-entries (cw/lookup cache path) stamp))]
    (if (some? hit)
      hit
      (let [cp (resolve)]
        (when-let [slot (classpath-slot stamp cp)]
          (cw/miss cache path slot))
        cp))))

(defn resolve-classpath
  "Resolve a target project's classpath without loading dependencies into Hive.

   Memoised per project by deps.edn content hash; a miss pays the
   `clojure -Spath` subprocess. Returns a vector of classpath entries;
   timeout/failure degrades to []."
  [project-dir]
  (cached-classpath-in classpath-cache project-dir #(spawn-classpath project-dir)))

(defn project->dependency-entries
  "Full dependency surface: exported call semantics plus exact macro bodies."
  [project-dir]
  (merge (project->entries project-dir)
         (classpath->macro-entries project-dir (resolve-classpath project-dir))))

;; =============================================================================
;; Contracts. `SemanticEntry` is the snippet both projections emit; its tags
;; carry the qn the map is keyed by. Paths are `:any` path-likes where the
;; code coerces with `str` / `java.io.File.`.
;; =============================================================================

(def SemanticEntry
  "A qn-keyed dependency snippet (`mapping->entry` / `macro-entry`)."
  [:map
   [:type [:= "snippet"]]
   [:content [:maybe :string]]
   [:tags [:vector :string]]
   [:duration [:= "long"]]])

(def EntriesByQn
  "{qn semantic-entry}."
  [:map-of :string SemanticEntry])

(def KondoConfig
  "A parsed clj-kondo config, as far as `config->entries` reads it. Heads are
   symbols or strings; the semantics value is whatever the config holds."
  [:map
   [:lint-as {:optional true}
    [:map-of {:gen/max 3}
     [:or [:symbol {:gen/elements ['a.b/m 'c.d/n 'bare]}]
      [:string {:gen/elements ["e.f/o" "plain"]}]]
     :any]]
   [:hooks {:optional true}
    [:map
     [:analyze-call {:optional true} [:map-of {:gen/max 2} [:symbol {:gen/elements ['h.i/p 'q]}] :any]]
     [:macroexpand {:optional true} [:map-of {:gen/max 2} [:symbol {:gen/elements ['j.k/r]}] :any]]]]
   [:config-in-call {:optional true} [:map-of {:gen/max 2} [:symbol {:gen/elements ['l.m/s]}] :any]]])

(def Provenance
  "Where a dependency source came from."
  [:map
   [:file {:optional true} [:string {:gen/elements ["/deps/a.clj"]}]]
   [:archive {:optional true} [:string {:gen/elements ["/m2/x.jar"]}]]
   [:entry {:optional true} [:string {:gen/elements ["x/y.clj"]}]]])

(def MacroSource
  "Dependency source text. The pool mixes macro-bearing, macro-free,
   ns-less and prose-only sources."
  [:string {:gen/elements ["(ns d.m) (defmacro when2 [t & b] `(when ~t ~@b))"
                           "(ns d.m) (defn f [x] x)"
                           "(defmacro orphan [] nil)"
                           "(ns d.m) ;; use defmacro here\n(def x 1)"
                           "(ns d.m) (core/defmacro m2 [x] x) (defmacro ^:private m3 [] 1)"]}])

(def Stamp
  "[mtime length] of a cached file."
  [:tuple :int :int])

(def CacheSlot
  "A cache lookup result: a {:stamp :entries} slot when filled, but any value
   (nil, a partial map, a foreign entry) on a miss; `fresh-entries` checks it
   with `map?` and the stamp."
  :any)

(def CacheAtom
  "A clojure.core.cache.wrapped atom."
  [:fn {:error/message "a wrapped cache atom"} #(instance? clojure.lang.IDeref %)])

(def RunResult
  "One `run-bounded` slot: the fn's value, or the failure markers."
  :any)

(m/=> config->entries [:=> [:cat :any KondoConfig] EntriesByQn])
(m/=> config-files [:=> [:cat :any] [:vector :string]])
(m/=> read-config [:=> [:cat :any] :any])
(m/=> project->entries [:=> [:cat :any] EntriesByQn])
(m/=> may-define-macro? [:=> [:cat :any] :boolean])
(m/=> source->macro-entries [:=> [:cat [:maybe MacroSource] Provenance] EntriesByQn])
(m/=> fresh-entries [:=> [:cat CacheSlot :any] :any])
(m/=> cached-entries-in [:=> [:cat CacheAtom [:fn #(instance? java.io.File %)] ifn?] :any])
(m/=> run-bounded [:=> [:cat [:int {:min 1}] :int ifn? [:sequential :any]] [:vector RunResult]])
(m/=> slots-to-prune [:=> [:cat [:sequential [:tuple :string :int]] [:int {:min 0}]] [:set :string]])
(m/=> default-disk-slot-dir [:=> [:cat] [:fn #(instance? java.io.File %)]])
(m/=> jar-slot-key [:=> [:cat [:fn #(instance? java.io.File %)]] [:re #"^[0-9a-f]{64}$"]])
(m/=> read-disk-slot [:=> [:cat :any [:fn #(instance? java.io.File %)]] [:maybe map?]])
(m/=> write-disk-slot! [:=> [:cat :any [:fn #(instance? java.io.File %)] map?] :any])
(m/=> classpath->macro-entries [:function
                                [:=> [:cat :any [:sequential :any]] EntriesByQn]
                                [:=> [:cat :any [:sequential :any] map?] EntriesByQn]])
(m/=> deps-stamp [:=> [:cat :any] [:maybe [:re #"^[0-9a-f]{64}$"]]])
(m/=> classpath-slot [:=> [:cat :any :any] [:maybe [:map [:stamp :string] [:entries [:vector :any]]]]])
(m/=> cached-classpath-in [:=> [:cat CacheAtom :any ifn?] :any])
(m/=> resolve-classpath [:=> [:cat :any] [:vector :string]])
(m/=> project->dependency-entries [:=> [:cat :any] EntriesByQn])
