;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.formulas.verification-process
  "Capability-gated OS process boundary for formula verification."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-dsl.result :as r]
            [malli.core :as m]
            [clojure.set :as set]
            [clojure.edn :as edn]
            [hive-carto.cartography.formulas.invocation :as invocation]
            [hive-carto.cartography.formulas.verification-containment :as containment])
  (:import [java.io ByteArrayOutputStream InputStream]
           [java.nio.charset StandardCharsets]
           [java.nio.file FileVisitOption Files LinkOption Path Paths]
           [java.nio.file.attribute FileAttribute]
           [java.util.concurrent TimeUnit]
[java.nio.channels Channels]
[java.nio.file StandardOpenOption]))

(def verification-temp-prefix
  "hive-formula-verify-")

(def verification-marker-name
  ".hive-formula-verification.edn")

(def sandbox-capability
  :sandbox/os)

(def default-bubblewrap-binary
  "/usr/bin/bwrap")

(def sandbox-owned-root
  "/work/session")

(def sandbox-private-tmp
  "/tmp")

(def allowed-environment-keys
  #{"HOME" "LANG" "LC_ALL" "PWD" "TEMP" "TMP" "TMPDIR" "TZ"})

(def forbidden-environment-keys
  #{"BB_MCP_NREPL_PORT"
    "BB_MCP_PROJECT_DIR"
    "CIDER_NREPL_PORT"
    "CLJ_NREPL_PORT"
    "CLOJURE_LOAD_PATH"
    "HIVE_MCP_PORT"
    "HIVE_MCP_PROJECT_DIR"
    "JAVA_TOOL_OPTIONS"
    "JDK_JAVA_OPTIONS"
    "NREPL_PORT"
    "OPENAI_API_KEY"
    "ANTHROPIC_API_KEY"
    "AWS_ACCESS_KEY_ID"
    "AWS_SECRET_ACCESS_KEY"
    "GITHUB_TOKEN"})

(def forbidden-special-mount-roots
  ["/proc" "/dev" "/sys" "/run"])

(def forbidden-broad-mount-roots
  ["/home" "/usr" "/etc" "/var"])

(def process-resource-limits
  {:nproc 8192
   :nofile 8192
   :fsize-bytes 16777216
   :tmpfs-home-bytes 16777216
   :tmpfs-tmp-bytes 67108864
   :jvm-max-heap "256m"
   :jvm-max-metaspace "128m"
   :jvm-max-direct-memory "64m"
   :jvm-thread-stack "512k"
   :jvm-active-processors 2})

(def CommandArgument
  [:and
   [:string {:max 1048576}]
   [:fn {:error/message "must not contain NUL"}
    #(not (str/includes? % (str \u0000)))]])

(def NonBlankString
  [:and CommandArgument
   [:fn {:error/message "must not be blank"} (complement str/blank?)]])

(def VerificationMount
  [:map {:closed true}
   [:path NonBlankString]
   [:provenance
    [:enum :java-runtime
     :materialized-source
     :worker-control
     :target-classpath
     :tool-classpath]]])

(def VerificationRequest
  "The closed process request. The launch is the domain's closed
   JavaInvocation, never an argv: the boundary compiles it LAST, so its mounts
   come from the invocation's own MountProjections and nothing is recovered by
   scanning a command vector. The read-only manifest is DERIVED in
   `validate-request`, so a caller cannot hand in one that disagrees."
  [:map {:closed true}
   [:invocation invocation/JavaInvocation]
   [:cwd NonBlankString]
   [:owned-root NonBlankString]
   [:writable-output-root NonBlankString]
   [:ownership-marker NonBlankString]
   [:ownership-token NonBlankString]
   [:read-only-mounts [:vector {:max 4096} VerificationMount]]
   [:timeout-ms [:int {:min 1 :max 300000}]]
   [:stdout-limit-bytes [:int {:min 1 :max 1048576}]]
   [:stderr-limit-bytes [:int {:min 1 :max 1048576}]]
   ;; :sandbox/os is always required; :sandbox/cgroup is REQUESTABLE and refused
   ;; when the process provides no containment adapter. Asking for it is how a
   ;; caller buys hard descendant bounds instead of prlimit compatibility ones.
   [:required-capabilities
    [:set {:min 1 :max 2}
     [:enum :sandbox/os :sandbox/cgroup]]]])

(def ExecutionView
  [:map {:closed true}
   [:host-root NonBlankString]
   [:guest-root NonBlankString]
   [:host-output NonBlankString]
   [:guest-output NonBlankString]
   [:guest-tmp NonBlankString]])

(defprotocol IVerificationProcess
  "DDD port for capability-gated execution of generated verification code."
  (process-capabilities [this]
    "Return runtime-probed capability evidence.")
  (execution-view [this session]
    "Return host/guest path projection data for one owned session.")
  (run-verification! [this request]
    "Execute one closed VerificationRequest, returning a Result."))

(defn- path-of
  ^Path [value]
  (Paths/get (str value) (make-array String 0)))

(defn- normalized-absolute
  ^Path [value]
  (-> (path-of value) .toAbsolutePath .normalize))

(defn- system-temp-root
  ^Path []
  (.toRealPath (path-of (System/getProperty "java.io.tmpdir"))
               (make-array LinkOption 0)))

(defn sanitized-environment
  "Exact deterministic child environment. Parent environment is never merged."
  [_owned-root]
  {"HOME" (str sandbox-owned-root "/sandbox-home")
   "LANG" "C.UTF-8"
   "LC_ALL" "C.UTF-8"
   "PWD" sandbox-owned-root
   "TEMP" sandbox-private-tmp
   "TMP" sandbox-private-tmp
   "TMPDIR" sandbox-private-tmp
   "TZ" "UTC"})

(defn owned-path-in-sandbox
  "Translate one validated owned path to its stable sandbox location."
  [owned-root value]
  (let [root (normalized-absolute owned-root)
        candidate (normalized-absolute value)]
    (when-not (.startsWith candidate root)
      (throw (ex-info "path escapes owned verification root"
                      {:path (str candidate)
                       :owned-root (str root)})))
    (str (.normalize
          (.resolve (path-of sandbox-owned-root)
                    (.relativize root candidate))))))

(defn project-owned-path
  "Project a host-owned path through an adapter ExecutionView."
  [{:keys [host-root guest-root] :as view} value]
  (when-not (m/validate ExecutionView view)
    (throw (ex-info "verification execution view is invalid"
                    {:explain (m/explain ExecutionView view)})))
  (let [host (normalized-absolute host-root)
        candidate (normalized-absolute value)]
    (when-not (.startsWith candidate host)
      (throw (ex-info "path escapes execution view host root"
                      {:path (str candidate)
                       :host-root (str host)})))
    (str (.normalize
          (.resolve (path-of guest-root)
                    (.relativize host candidate))))))

(defn identity-execution-view
  "Identity projection for explicit in-process test adapters."
  [{:keys [root output-root]}]
  {:host-root (str (normalized-absolute root))
   :guest-root (str (normalized-absolute root))
   :host-output (str (normalized-absolute output-root))
   :guest-output (str (normalized-absolute output-root))
   :guest-tmp (System/getProperty "java.io.tmpdir")})

(defn- bubblewrap-execution-view
  [{:keys [root owned-root output-root writable-output-root]}]
  (let [host-root (or root owned-root)
        host-output (or output-root writable-output-root)]
    {:host-root (str (normalized-absolute host-root))
     :guest-root sandbox-owned-root
     :host-output (str (normalized-absolute host-output))
     :guest-output (owned-path-in-sandbox host-root host-output)
     :guest-tmp sandbox-private-tmp}))

(defn- read-marker-nofollow
  [^Path marker-path]
  (with-open [channel
              (Files/newByteChannel
               marker-path
               (into #{} [StandardOpenOption/READ LinkOption/NOFOLLOW_LINKS])
               (make-array FileAttribute 0))
              input (Channels/newInputStream channel)]
    (let [bytes (.readNBytes input 4097)]
      (when (> (alength bytes) 4096)
        (throw (ex-info "ownership marker exceeds byte limit"
                        {:marker (str marker-path)
                         :limit-bytes 4096})))
      (edn/read-string (String. bytes StandardCharsets/UTF_8)))))

(defn- unix-link-count
  [^Path path]
  (try
    (long (Files/getAttribute path "unix:nlink"
                              (into-array LinkOption
                                          [LinkOption/NOFOLLOW_LINKS])))
    (catch UnsupportedOperationException _ 1)
    (catch IllegalArgumentException _ 1)))

(defn- validate-owned-tree!
  [^Path root]
  (with-open [paths (Files/walk root (make-array FileVisitOption 0))]
    (doseq [^Path path (iterator-seq (.iterator paths))]
      (when (Files/isSymbolicLink path)
        (throw (ex-info "owned verification tree contains a symbolic link"
                        {:path (str path)})))
      (when (and (Files/isRegularFile
                  path
                  (into-array LinkOption [LinkOption/NOFOLLOW_LINKS]))
                 (> (unix-link-count path) 1))
        (throw (ex-info "owned verification tree contains a hard-linked file"
                        {:path (str path)})))))
  true)

(defn- validate-read-only-tree!
  [^Path root]
  (when (Files/isDirectory
         root
         (into-array LinkOption [LinkOption/NOFOLLOW_LINKS]))
    (with-open [paths (Files/walk root (make-array FileVisitOption 0))]
      (doseq [^Path path (iterator-seq (.iterator paths))]
        (let [directory?
              (Files/isDirectory
               path
               (into-array LinkOption [LinkOption/NOFOLLOW_LINKS]))
              regular?
              (Files/isRegularFile
               path
               (into-array LinkOption [LinkOption/NOFOLLOW_LINKS]))]
          (when (Files/isSymbolicLink path)
            (throw (ex-info "read-only mount tree contains a symbolic link"
                            {:path (str path)})))
          (when-not (or directory? regular?)
            (throw (ex-info "read-only mount tree contains an unsupported file"
                            {:path (str path)
                             :reason :unsupported-file-type})))
          (when (and regular? (> (unix-link-count path) 1))
            (throw (ex-info "read-only mount tree contains a hard-linked file"
                            {:path (str path)})))))))
  true)

(defn- directory-empty?
  [^Path directory]
  (with-open [entries (Files/list directory)]
    (not (.isPresent (.findAny entries)))))

(defn- validate-owned-paths!
  [{:keys [cwd owned-root writable-output-root
           ownership-marker ownership-token]}]
  (let [root-path (normalized-absolute owned-root)
        cwd-path (normalized-absolute cwd)
        output-path (normalized-absolute writable-output-root)
        marker-path (normalized-absolute ownership-marker)
        temp-root (system-temp-root)]
    (when-not (Files/isDirectory root-path (make-array LinkOption 0))
      (throw (ex-info "owned root must be an existing directory"
                      {:owned-root (str root-path)})))
    (when (Files/isSymbolicLink root-path)
      (throw (ex-info "owned root must not be a symbolic link"
                      {:owned-root (str root-path)})))
    (let [root (.toRealPath root-path (make-array LinkOption 0))
          actual-cwd (.toRealPath cwd-path (make-array LinkOption 0))
          actual-output (.toRealPath output-path (make-array LinkOption 0))
          expected-marker (.resolve root verification-marker-name)]
      (when-not (and (= temp-root (.getParent root))
                     (str/starts-with? (str (.getFileName root))
                                       verification-temp-prefix))
        (throw (ex-info "owned root lacks verification temp provenance"
                        {:owned-root (str root)
                         :expected-parent (str temp-root)})))
      (when-not (.startsWith actual-cwd root)
        (throw (ex-info "verification cwd escapes owned root"
                        {:cwd (str actual-cwd) :owned-root (str root)})))
      (when-not (and (Files/isDirectory
                      actual-output
                      (into-array LinkOption [LinkOption/NOFOLLOW_LINKS]))
                     (not (Files/isSymbolicLink output-path))
                     (= root (.getParent actual-output)))
        (throw (ex-info "writable output must be one owned direct child"
                        {:output-root (str actual-output)
                         :owned-root (str root)})))
      (when-not (directory-empty? actual-output)
        (throw (ex-info "writable output channel must start empty"
                        {:output-root (str actual-output)})))
      (when-not (= expected-marker marker-path)
        (throw (ex-info "ownership marker path is not canonical"
                        {:marker (str marker-path)
                         :expected (str expected-marker)})))
      (when-not (Files/isRegularFile marker-path
                                     (into-array LinkOption
                                                 [LinkOption/NOFOLLOW_LINKS]))
        (throw (ex-info "ownership marker is absent or unsafe"
                        {:marker (str marker-path)})))
      (let [marker-data (read-marker-nofollow marker-path)]
        (when-not (and (map? marker-data)
                       (= ownership-token (:token marker-data)))
          (throw (ex-info "ownership token does not match marker"
                          {:marker (str marker-path)}))))
      (validate-owned-tree! root)
      {:root root
       :cwd actual-cwd
       :output actual-output
       :marker marker-path})))

(defn- home-root
  "The JVM's `user.home` as a comparable Path: its real path when it exists,
   else its normalized absolute path. A home that does not exist (a test JVM
   whose `-Duser.home=target/test-home` was never created) cannot be a mount
   target, so it only has to compare, not resolve; `.toRealPath` on it threw
   NoSuchFileException and failed every request as request-invalid."
  ^Path []
  (let [home (normalized-absolute (System/getProperty "user.home"))]
    (if (Files/exists home (make-array LinkOption 0))
      (.toRealPath home (make-array LinkOption 0))
      home)))

(defn- validate-read-only-path!
  [^Path owned-root value]
  (let [path (normalized-absolute value)
        filesystem-root (.getRoot path)
        temp-root (system-temp-root)
        home-root (home-root)
        broad-roots (into #{filesystem-root temp-root home-root}
                          (map normalized-absolute)
                          forbidden-broad-mount-roots)
        special-roots (mapv normalized-absolute
                            forbidden-special-mount-roots)]
    (when-not (Files/exists path
                            (into-array LinkOption
                                        [LinkOption/NOFOLLOW_LINKS]))
      (throw (ex-info "read-only mount does not exist" {:path (str path)})))
    (when (Files/isSymbolicLink path)
      (throw (ex-info "read-only mount must already be canonical"
                      {:path (str path)})))
    (when-not (or (Files/isRegularFile
                   path
                   (into-array LinkOption [LinkOption/NOFOLLOW_LINKS]))
                  (Files/isDirectory
                   path
                   (into-array LinkOption [LinkOption/NOFOLLOW_LINKS])))
      (throw (ex-info "read-only mount must be a regular file or directory"
                      {:path (str path)})))
    (let [real (.toRealPath path (make-array LinkOption 0))
          project-root?
          (and (Files/isDirectory real (make-array LinkOption 0))
               (or (Files/exists (.resolve real "deps.edn")
                                 (make-array LinkOption 0))
                   (Files/exists (.resolve real ".hive-project.edn")
                                 (make-array LinkOption 0))))
          external-temp?
          (and (.startsWith real temp-root)
               (not (.startsWith real owned-root)))]
      (when (or (contains? broad-roots real)
                (= real owned-root)
                project-root?
                external-temp?
                (some #(.startsWith real ^Path %) special-roots))
        (throw (ex-info "read-only mount is broad, special, temporary, or project-root"
                        {:path (str real)})))
      (validate-read-only-tree! real)
      (when (and (Files/isRegularFile
                  real
                  (into-array LinkOption [LinkOption/NOFOLLOW_LINKS]))
                 (> (unix-link-count real) 1))
        (throw (ex-info "read-only mount is a hard-linked file"
                        {:path (str real)})))
      real)))

(defn- validate-read-only-mount!
  [^Path owned-root {:keys [path provenance] :as mount}]
  (let [real (validate-read-only-path! owned-root path)
        regular? (Files/isRegularFile
                  real
                  (into-array LinkOption [LinkOption/NOFOLLOW_LINKS]))
        inside-owned? (.startsWith real owned-root)]
    (cond
      (= :java-runtime provenance)
      (when-not (and regular? (Files/isExecutable real))
        (throw (ex-info "Java runtime mount must be an executable file"
                        {:path (str real)})))

      (contains? #{:materialized-source :worker-control} provenance)
      (when-not inside-owned?
        (throw (ex-info "owned mount provenance escaped session root"
                        {:path (str real) :provenance provenance})))

      (contains? #{:target-classpath :tool-classpath} provenance)
      (when inside-owned?
        (throw (ex-info "external classpath provenance points inside session"
                        {:path (str real) :provenance provenance}))))
    (assoc mount :path (str real))))

(def ^:private manifest-roles
  "MountProjection roles whose hosts the read-only manifest must name: the
   executable and the classpath. The session directory is the owned root,
   which the boundary mounts itself."
  #{:java :classpath})

(defn- compile-invocation
  "Compile the request's JavaInvocation for `adapter` against `owned-root`,
   throwing the constructor's refusal. The boundary never reads an argv back:
   every path it mounts comes from these MountProjections."
  [invocation adapter owned-root]
  (let [plan (invocation/project invocation adapter (str owned-root))]
    (when (r/err? plan)
      (throw (ex-info "verification invocation is invalid"
                      {:reasons (:reasons plan) :adapter adapter})))
    (:ok plan)))

(defn- invocation-manifest-paths
  "Real host paths the invocation names as executable or classpath, read
   from its own MountProjections. Each must exist and be absolute."
  [invocation owned-root]
  (into #{}
        (comp (filter #(some manifest-roles (:roles %)))
              ;; the owned root is mounted by the boundary itself, never as a
              ;; read-only manifest row (validate-read-only-path! refuses it)
              (remove #(= (str owned-root) (:host %)))
              (map (fn [{:keys [host]}]
                     (let [absolute (normalized-absolute host)]
                       (when-not (Files/exists absolute
                                               (make-array LinkOption 0))
                         (throw (ex-info "invocation path does not exist"
                                         {:path (str absolute)})))
                       (str (.toRealPath absolute
                                         (make-array LinkOption 0)))))))
        (:mounts (compile-invocation invocation :identity owned-root))))

(defn validate-request
  "Validate internal closed shape, ownership, command-derived mounts, and limits."
  [request]
  (if-not (m/validate VerificationRequest request)
    (r/err :formula/verification-request-invalid
           {:explain
            (m/explain
             VerificationRequest
             (if (map? request)
               (assoc request :ownership-token "<redacted>")
               request))})
    (try
      ;; Two legal shapes and no others: an OS sandbox alone, or the OS sandbox
      ;; plus hard descendant containment. :sandbox/os is never droppable —
      ;; asking only for :sandbox/cgroup would trade the sandbox for the cage.
      (when-not (contains? #{#{sandbox-capability}
                             #{sandbox-capability
                               containment/containment-capability}}
                           (:required-capabilities request))
        (throw (ex-info "sandbox capability requirement cannot be weakened"
                        {:required-capabilities
                         (:required-capabilities request)})))
      (let [{:keys [root cwd output marker]} (validate-owned-paths! request)
            java (get-in request [:invocation :java])
            executable (-> java
                           normalized-absolute
                           (.toRealPath (make-array LinkOption 0)))
            mounts (mapv #(validate-read-only-mount! root %)
                         (:read-only-mounts request))
            mount-paths (into #{} (map :path) mounts)
            command-paths (invocation-manifest-paths (:invocation request) root)
            java-mounts (into #{}
                              (comp (filter #(= :java-runtime
                                                (:provenance %)))
                                    (map :path))
                              mounts)]
        ;; :java is absolute and clean by the JavaInvocation schema.
        (when-not (Files/isExecutable executable)
          (throw (ex-info "verification executable is not executable"
                          {:executable (str executable)})))
        (when-not (= (count mounts) (count mount-paths))
          (throw (ex-info "verification mounts must be unique"
                          {:mount-count (count mounts)})))
        (when (some #(.startsWith (normalized-absolute (:path %)) output)
                    mounts)
          (throw (ex-info "read-only mount overlaps writable output channel"
                          {:output-root (str output)})))
        (when-not (= command-paths mount-paths)
          (throw (ex-info "mount manifest must exactly match command paths"
                          {:command-path-count (count command-paths)
                           :mount-path-count (count mount-paths)})))
        (when-not (= #{(str executable)} java-mounts)
          (throw (ex-info "command executable lacks exact Java provenance"
                          {:executable (str executable)})))
        (r/ok (assoc request
                     :cwd (str cwd)
                     :owned-root (str root)
                     :writable-output-root (str output)
                     :ownership-marker (str marker)
                     :read-only-mounts mounts)))
      (catch Throwable throwable
        (r/err :formula/verification-request-invalid
               {:message (ex-message throwable)
                :data (ex-data throwable)})))))

(defn- bounded-drain
  [^InputStream stream limit]
  (future
    (with-open [input stream
                output (ByteArrayOutputStream.)]
      (let [buffer (byte-array 8192)]
        (loop [seen 0]
          (let [read-count (.read input buffer)]
            (if (neg? read-count)
              {:text (String. (.toByteArray output) StandardCharsets/UTF_8)
               :bytes-seen seen
               :truncated? (> seen limit)}
              (let [remaining (max 0 (- limit (.size output)))
                    retained (min read-count remaining)]
                (when (pos? retained)
                  (.write output buffer 0 retained))
                (recur (+ seen read-count))))))))))

(defn- await-drain
  [drain ^InputStream stream]
  (let [result (deref drain 5000 ::drain-timeout)]
    (if (= ::drain-timeout result)
      (do
        (try (.close stream) (catch Throwable _ nil))
        (future-cancel drain)
        {:text ""
         :bytes-seen 0
         :truncated? true
         :drain-timeout? true})
      result)))

(defn- descendant-handles
  [^Process process]
  (with-open [stream (.descendants (.toHandle process))]
    (vec (iterator-seq (.iterator stream)))))

(defn- terminate-tree!
  "Terminate only descendants of process, then process itself."
  [^Process process]
  (let [children (vec (reverse (descendant-handles process)))]
    (doseq [^java.lang.ProcessHandle handle children]
      (when (.isAlive handle)
        (.destroy handle)))
    (doseq [^java.lang.ProcessHandle handle children]
      (when (.isAlive handle)
        (.destroyForcibly handle)))
    (when (.isAlive process)
      (.destroy process))
    (when (and (.isAlive process)
               (not (.waitFor process 250 TimeUnit/MILLISECONDS)))
      (.destroyForcibly process))
    (.waitFor process 5000 TimeUnit/MILLISECONDS)
    {:scope :spawned-process-tree
     :descendants-observed (count children)
     :descendants-alive-after
     (count (filter #(.isAlive ^java.lang.ProcessHandle %) children))
     :root-alive-after (.isAlive process)}))

(defn- resource-limited-command
  "prlimit argv for `command`, then (when asked) wrapped in a disposable cgroup
   scope. Returns
   {:command argv :limits limits :containment nil|{:unit .. :evidence ..}}.

   Two distinct limit maps meet here and must not be conflated: `process-limits`
   are prlimit's per-process ceilings (reported as :limits), while `cgroup-limits`
   are the descendant-set bounds the cgroup scope enforces (reported inside
   :containment). Naming them separately is what keeps the evidence honest.

   The wrap is fail-closed: `contained-command` probes the adapter and answers a
   verification-capability-shortfall Result instead of an argv when containment
   is unavailable, so no process is ever created under a weakened boundary.
   `token` must be unique per run; a reused unit name makes systemd-run fail."
  ([command timeout-ms] (resource-limited-command command timeout-ms nil))
  ([command timeout-ms {:keys [containment token cgroup-limits]
                        :or {cgroup-limits containment/containment-limits}}]
   (let [prlimit (path-of "/usr/bin/prlimit")
         cpu-seconds (max 2 (+ 2 (long (Math/ceil (/ timeout-ms 1000.0)))))
         process-limits (assoc process-resource-limits :cpu-seconds cpu-seconds)]
     (when-not (Files/isExecutable prlimit)
       (throw (ex-info "prlimit is unavailable"
                       {:shortfall :sandbox/resource-limits
                        :path (str prlimit)})))
     (let [limited
           (vec
            (concat
             [(str prlimit)
              (str "--nproc=" (:nproc process-limits)
                   ":" (:nproc process-limits))
              (str "--nofile=" (:nofile process-limits)
                   ":" (:nofile process-limits))
              (str "--fsize=" (:fsize-bytes process-limits)
                   ":" (:fsize-bytes process-limits))
              (str "--cpu=" cpu-seconds ":" cpu-seconds)
              "--"]
             command))]
       (if-not containment
         {:command limited :limits process-limits :containment nil}
         (let [wrapped (containment/contained-command
                        containment token cgroup-limits limited)]
           (if (r/err? wrapped)
             wrapped
             {:command (:command (:ok wrapped))
              :limits process-limits
              :containment {:unit (:unit (:ok wrapped))
                            :evidence (:evidence (:ok wrapped))}})))))))

(defn- run-host-process!
  "Run `command` under prlimit, and under `opts`' containment adapter when one is
   supplied. Returns the process result plus :containment evidence.

   Two environment concerns the containment wiring must respect:

   - `systemd-run --user` is the OUTERMOST process and the child environment is
     cleared to `environment`, so the wrapper itself cannot see the user manager
     without XDG_RUNTIME_DIR / DBUS_SESSION_BUS_ADDRESS. Those two keys are added
     for the wrapper ONLY; bubblewrap re-clears the environment with --clearenv,
     so the sandboxed worker still observes exactly `environment`.
   - the scope is reaped in `finally`, after the process tree is terminated, so
     no descendant outlives the run even on the timeout path."
  ([command cwd environment timeout-ms stdout-limit stderr-limit]
   (run-host-process! command cwd environment timeout-ms stdout-limit
                      stderr-limit nil))
  ([command cwd environment timeout-ms stdout-limit stderr-limit opts]
   (let [{limited-command :command
          limits :limits
          containment-evidence :containment}
         (resource-limited-command command timeout-ms opts)
         adapter (:containment opts)
         unit (get-in containment-evidence [:unit])
         child-environment
         (cond-> environment
           ;; Look up only the keys the wrapper needs, never the whole
           ;; environment, so nothing else is read on the JVM side either.
           adapter (merge (containment/wrapper-environment
                           (into {}
                                 (map (fn [k] [k (System/getenv ^String k)]))
                                 containment/wrapper-environment-keys))))
         builder (doto (ProcessBuilder. ^java.util.List limited-command)
                   (.directory (io/file cwd))
                   (.redirectErrorStream false))
         builder-environment (.environment builder)
         _ (.clear builder-environment)
         _ (.putAll builder-environment child-environment)
         process (.start builder)
         stdout-stream (.getInputStream process)
         stderr-stream (.getErrorStream process)]
     (try
       (try (.close (.getOutputStream process)) (catch Throwable _ nil))
       (let [stdout* (bounded-drain stdout-stream stdout-limit)
             stderr* (bounded-drain stderr-stream stderr-limit)
             finished? (.waitFor process
                                 (long timeout-ms)
                                 TimeUnit/MILLISECONDS)
             termination
             (when-not finished?
               {:attempts [(terminate-tree! process)
                           (terminate-tree! process)]})
             stdout (await-drain stdout* stdout-stream)
             stderr (await-drain stderr* stderr-stream)]
         {:exit (when finished? (.exitValue process))
          :timed-out? (not finished?)
          :termination-evidence termination
          :limits limits
          :stdout (:text stdout)
          :stderr (:text stderr)
          :stdout-bytes-seen (:bytes-seen stdout)
          :stderr-bytes-seen (:bytes-seen stderr)
          :stdout-truncated? (:truncated? stdout)
          :stderr-truncated? (:truncated? stderr)
          :drain-timeout? (boolean
                           (or (:drain-timeout? stdout)
                               (:drain-timeout? stderr)))
          :containment containment-evidence})
       (finally
         (when (.isAlive process)
           (terminate-tree! process))
         (when (and adapter unit)
           ;; Best effort by design: the process is already gone, and a reap that
           ;; fails must not mask the run's outcome. Exit 5 means the scope ended
           ;; on its own under --collect, which is the success shape.
           (try (containment/reap! adapter unit) (catch Throwable _ nil)))
         (try (.close stdout-stream) (catch Throwable _ nil))
         (try (.close stderr-stream) (catch Throwable _ nil))
         (try (.close (.getOutputStream process)) (catch Throwable _ nil)))))))

(defn- existing-runtime-roots
  "Narrow runtime mounts: Java image plus platform/Homebrew ABI libraries."
  []
  (let [java-home (normalized-absolute (System/getProperty "java.home"))
        cellar (some #(when (= "Cellar" (str (.getFileName ^Path %))) %)
                     (take-while some? (iterate #(.getParent ^Path %) java-home)))
        brew-prefix (some-> ^Path cellar .getParent)
        candidates (cond-> [java-home
                            (path-of "/lib")
                            (path-of "/lib64")]
                     brew-prefix
                     (into [(.resolve ^Path brew-prefix "lib")
                            (.resolve ^Path brew-prefix
                                      "opt/zlib-ng-compat/lib")
                            (.resolve ^Path brew-prefix "opt/zlib/lib")]))]
    (->> candidates
         (map normalized-absolute)
         (filter #(Files/exists ^Path % (make-array LinkOption 0)))
         (map str)
         distinct
         vec)))

(defn- under-any?
  [^Path path roots]
  (some #(.startsWith path (normalized-absolute %)) roots))

(defn runtime-link-mounts
  "Out-of-image symlink targets a runtime image depends on.

   Distro JDKs (Debian/Ubuntu openjdk) ship `conf/security/java.security`,
   `lib/security/cacerts`, `lib/jvm.cfg` and friends as symlinks into
   /etc. Binding only the image leaves them dangling inside the sandbox and
   the child JVM dies the first time it initialises java.security. Returns
   `{:source real-target :target link-target}` pairs, one per symlink under
   `image-root` whose target leaves the image, exists on the host, and does
   not fall under one of `mounted-roots`. Each is an exact file or directory
   mount, never a parent of it."
  [image-root mounted-roots]
  (let [root (normalized-absolute image-root)]
    (if-not (Files/isDirectory root (make-array LinkOption 0))
      []
      (with-open [paths (Files/walk root (make-array FileVisitOption 0))]
        (->> (iterator-seq (.iterator paths))
             (filter #(Files/isSymbolicLink ^Path %))
             (keep
              (fn [^Path link]
                (let [target (.normalize
                              (.resolve (.getParent link)
                                        (Files/readSymbolicLink link)))]
                  (when (and (not (.startsWith target root))
                             (not (under-any? target mounted-roots))
                             (Files/exists link (make-array LinkOption 0)))
                    {:source (str (.toRealPath link (make-array LinkOption 0)))
                     :target (str target)}))))
             (sort-by :target)
             (reduce (fn [acc {:keys [target] :as mount}]
                       (if (under-any? (path-of target) (map :target acc))
                         acc
                         (conj acc mount)))
                     []))))))

(defn- runtime-link-mount-args
  []
  (let [roots (existing-runtime-roots)]
    (mapcat (fn [{:keys [source target]}] ["--ro-bind" source target])
            (runtime-link-mounts (System/getProperty "java.home") roots))))

(defn- mount-args
  [flag paths]
  (mapcat (fn [path] [flag (str path) (str path)]) paths))

(defn- environment-args
  [environment]
  (mapcat (fn [[key value]] ["--setenv" key value])
          (sort-by key environment)))

(defn- prepare-private-dirs!
  [owned-root]
  (let [root (normalized-absolute owned-root)]
    (Files/createDirectories (.resolve root "sandbox-home")
                             (make-array FileAttribute 0))
    (sanitized-environment owned-root)))


(defn- sandbox-java-argv
  "The plan's argv with the two properties the boundary owns injected right
   after the executable. The JavaInvocation constructor refuses every -D, so
   nothing can shadow them."
  [argv]
  (into [(first argv)
         (str "-Djava.io.tmpdir=" sandbox-private-tmp)
         (str "-Duser.home=" sandbox-owned-root "/sandbox-home")]
        (rest argv)))

(defn- owned-guest?
  "True for a MountProjection the owned-root bind already makes visible: its
   guest lies at or under the sandbox's owned root."
  [{:keys [guest]}]
  (or (= guest sandbox-owned-root)
      (str/starts-with? guest (str sandbox-owned-root "/"))))

(defn bubblewrap-command
  "The bubblewrap argv for one request, compiled LAST from the request's
   JavaInvocation. Nothing is recovered from a command vector: the plan's
   MountProjections are the mounts, and the plan's argv is the worker launch.

   The owned root is bound read-only at `sandbox-owned-root`, its output
   channel read-write, and the marker read-only. Every projection the root
   already covers (the session, session-provenance classpath roots) needs no
   bind of its own. Every other projection (the JDK executable, external
   classpath entries at /opt/hive/cp/N/<name>) is bound by
   `invocation/bubblewrap-args`. prlimit and the cgroup scope wrap this argv
   from OUTSIDE in `resource-limited-command`, so no resource limit ever
   lives inside the sandbox argv."
  [binary
   {:keys [invocation owned-root ownership-marker]
    :as request}
   environment]
  (let [root (normalized-absolute owned-root)
        view (bubblewrap-execution-view request)
        plan (compile-invocation invocation :bubblewrap root)
        _ (when (contains? (:capabilities plan) :network)
            (throw (ex-info "the bubblewrap boundary unshares the network"
                            {:capabilities (:capabilities plan)})))
        sandbox-marker (owned-path-in-sandbox root ownership-marker)
        external-binds (invocation/bubblewrap-args
                        (update plan :mounts #(vec (remove owned-guest? %))))
        sandbox-command (sandbox-java-argv (:argv plan))]
    (vec
     (concat
      [binary
       "--die-with-parent"
       "--new-session"
       "--unshare-all"
       "--cap-drop" "ALL"
       "--hostname" "hive-verification"
       "--clearenv"]
      (environment-args environment)
      (mount-args "--ro-bind" (existing-runtime-roots))
      (runtime-link-mount-args)
      ["--dev" "/dev"
       "--proc" "/proc"
       "--dir" "/work"
       "--ro-bind" owned-root (:guest-root view)
       "--bind" (:host-output view) (:guest-output view)
       "--ro-bind" ownership-marker sandbox-marker]
      ;; one bind per external MountProjection, then the plan's own --chdir
      external-binds
      ["--size" (str (:tmpfs-home-bytes process-resource-limits))
       "--tmpfs" (get environment "HOME")
       "--size" (str (:tmpfs-tmp-bytes process-resource-limits))
       "--tmpfs" (:guest-tmp view)
       "--"]
      sandbox-command))))

(defn- delete-tree!
  [^Path root]
  (when (Files/exists root (make-array LinkOption 0))
    (with-open [paths (Files/walk root (make-array FileVisitOption 0))]
      (doseq [^Path path (reverse (sort-by #(.getNameCount ^Path %)
                                           (iterator-seq (.iterator paths))))]
        (Files/deleteIfExists path))))
  true)

(defn- trusted-bubblewrap-binary?
  [binary]
  (try
    (let [path (.toRealPath (path-of binary) (make-array LinkOption 0))
          uid (long (Files/getAttribute path "unix:uid"
                                        (make-array LinkOption 0)))
          mode (long (Files/getAttribute path "unix:mode"
                                         (make-array LinkOption 0)))]
      (and (= "bwrap" (str (.getFileName path)))
           (zero? uid)
           (zero? (bit-and mode 18))))
    (catch Throwable _ false)))

(defn- probe-bubblewrap
  [binary]
  (cond
    (not (and (.isAbsolute (path-of binary))
              (Files/isExecutable (path-of binary))))
    {:provided #{}
     :backend :bubblewrap
     :binary binary
     :probe {:status :unavailable
             :reason :binary-unavailable}}

    (not (trusted-bubblewrap-binary? binary))
    {:provided #{}
     :backend :bubblewrap
     :binary binary
     :probe {:status :unavailable
             :reason :binary-untrusted}}

    :else
    (let [root (Files/createTempDirectory
                "hive-formula-sandbox-probe-"
                (make-array FileAttribute 0))]
      (try
        (let [environment (prepare-private-dirs! root)
              output (.resolve root "probe-output")
              _ (Files/createDirectories output
                                         (make-array FileAttribute 0))
              marker (.resolve root "probe-marker")
              _ (spit (io/file (str marker)) "probe")
              version-result (run-host-process!
                              [binary "--version"]
                              (str root)
                              environment
                              5000
                              8192
                              8192)
              version-output (str/trim
                              (str (:stdout version-result)
                                   (:stderr version-result)))
              identity? (boolean
                         (re-find #"(?i)^bubblewrap\s+[0-9]"
                                  version-output))
              java (str (.resolve (normalized-absolute
                                   (System/getProperty "java.home"))
                                  "bin/java"))
              request {:invocation
                       {:java java
                        :jvm-opts []
                        :classpath [{:path (str root) :provenance :session}]
                        :main {:mode :java-version}
                        :request "probe-request.edn"
                        :response "probe-response.edn"
                        :cwd {:path (str root) :provenance :session}
                        :capabilities #{}}
                       :cwd (str root)
                       :owned-root (str root)
                       :writable-output-root (str output)
                       :ownership-marker (str marker)
                       :read-only-mounts
                       [{:path java :provenance :java-runtime}]}
              sandbox-result
              (when identity?
                (run-host-process!
                 (bubblewrap-command binary request environment)
                 (str root)
                 environment
                 5000
                 8192
                 8192))
              java-output (str (:stdout sandbox-result)
                               (:stderr sandbox-result))
              sentinel? (boolean
                         (re-find #"(?i)(openjdk|java) version"
                                  java-output))
              ok? (and identity?
                       sentinel?
                       (not (:timed-out? sandbox-result))
                       (= 0 (:exit sandbox-result)))]
          {:provided (if ok? #{sandbox-capability} #{})
           :backend :bubblewrap
           :binary (str (.toRealPath (path-of binary)
                                     (make-array LinkOption 0)))
           :version (when identity? version-output)
           :probe {:status (if ok? :ok :failed)
                   :reason (cond
                             (not identity?) :identity-mismatch
                             (not sentinel?) :sandbox-sentinel-missing
                             (:timed-out? sandbox-result) :timeout
                             (not= 0 (:exit sandbox-result)) :nonzero-exit
                             :else nil)
                   :exit (:exit sandbox-result)
                   :timed-out? (boolean (:timed-out? sandbox-result))}})
        (catch Throwable throwable
          {:provided #{}
           :backend :bubblewrap
           :binary binary
           :probe {:status :failed
                   :reason :probe-exception
                   :message (ex-message throwable)}})
        (finally
          (delete-tree! root))))))

(defn containment-report
  "Probe the (optional) containment adapter once. An absent adapter is reported,
   not thrown: containment is a strength a host may lack, and the capability gate
   — not this fn — is what turns 'lacks it' into a refusal. Never throws."
  [adapter]
  (if-not adapter
    {:available? false :reason :no-containment-adapter :backend nil}
    (try (containment/probe adapter)
         (catch Throwable throwable
           {:available? false
            :reason :probe-exception
            :message (ex-message throwable)}))))

(defrecord BubblewrapVerificationProcess [binary probe* containment*]
  IVerificationProcess
  (process-capabilities [_]
    (let [report @probe*
          sandboxed? (contains? (:provided report) sandbox-capability)
          contained (containment-report @containment*)]
      ;; Containment is claimed only when the sandbox it wraps is itself
      ;; available: a cgroup scope around a worker we cannot isolate is a cage
      ;; with the door open, and claiming it would let a request that asks for
      ;; both pass a gate it should have failed.
      (cond-> report
        (and sandboxed? (:available? contained))
        (update :provided conj containment/containment-capability)

        true
        (assoc :containment
               (select-keys contained [:available? :reason :backend])))))
  (execution-view [_ session]
    (bubblewrap-execution-view session))
  (run-verification! [this request]
    (let [validated (validate-request request)]
      (if (r/err? validated)
        validated
        (let [capability-report (process-capabilities this)
              provided (:provided capability-report)
              missing (set/difference
                       (:required-capabilities (:ok validated))
                       provided)]
          (if (seq missing)
            (r/err :formula/verification-capability-shortfall
                   {:shortfall (if (contains? missing
                                              containment/containment-capability)
                                 containment/containment-capability
                                 sandbox-capability)
                    :required-capabilities
                    (:required-capabilities (:ok validated))
                    :missing-capabilities missing
                    :capability-evidence capability-report})
            (try
              (let [request (:ok validated)
                    view (execution-view this request)
                    environment (prepare-private-dirs!
                                 (:owned-root request))
                    adapter @containment*
                    contained (:containment capability-report)
                    ;; A per-run token keeps the scope unit unique; a reused
                    ;; name makes systemd-run fail outright.
                    containment-opts
                    (when (:available? contained)
                      {:containment adapter
                       :token (str "run-" (random-uuid))})
                    result (run-host-process!
                            (bubblewrap-command binary request environment)
                            (:cwd request)
                            environment
                            (:timeout-ms request)
                            (:stdout-limit-bytes request)
                            (:stderr-limit-bytes request)
                            containment-opts)
                    contained-evidence (:containment result)
                    sandbox
                    {:backend :bubblewrap
                     :capabilities provided
                     :binary (:binary capability-report)
                     :version (:version capability-report)
                     :probe-status (get-in capability-report [:probe :status])
                     :environment-keys (vec (sort (keys environment)))
                     ;; What actually bounded the descendant set, as measured —
                     ;; nil :enforced means the run was NOT contained, and says
                     ;; so rather than leaving the absence to be inferred.
                     :containment
                     (if contained-evidence
                       {:enforced (:enforced (:evidence contained-evidence))
                        :unit (:unit contained-evidence)
                        :backend (get-in (:evidence contained-evidence)
                                         [:backend])}
                       {:enforced nil
                        :unit nil
                        :backend (:backend contained)
                        :reason (:reason contained)})
                     :workspace
                     {:guest-root (:guest-root view)
                      :guest-output (:guest-output view)
                      :guest-tmp (:guest-tmp view)
                      :root-read-only? true
                      :writable-scope :dedicated-output-channel}
                     :mount-provenance
                     {:runtime-root-count (count (existing-runtime-roots))
                      :runtime-link-count
                      (count (runtime-link-mounts
                              (System/getProperty "java.home")
                              (existing-runtime-roots)))
                      :entry-count (count (:read-only-mounts request))
                      :by-provenance
                      (frequencies (map :provenance
                                        (:read-only-mounts request)))
                      :source :invocation-projection
                      :broad-mounts false}
                     :limits
                     (assoc (:limits result)
                            :nproc-strength :compatibility-ceiling
                            :nofile-strength :bounded-mount-budget
                            :containment-strength
                            (if contained-evidence
                              :hard-descendant-bound
                              :compatibility-ceiling))
                     :timed-out? (:timed-out? result)
                     :stdout-truncated? (:stdout-truncated? result)
                     :stderr-truncated? (:stderr-truncated? result)
                     :drain-timeout? (:drain-timeout? result)}]
                (cond
                  (:timed-out? result)
                  (r/err :formula/verification-process-timeout
                         {:shortfall :process/timeout
                          :timeout-ms (:timeout-ms request)
                          :termination-evidence
                          (:termination-evidence result)
                          :stdout (:stdout result)
                          :stderr (:stderr result)
                          :sandbox sandbox})

                  (or (:stdout-truncated? result)
                      (:stderr-truncated? result)
                      (:drain-timeout? result))
                  (r/err :formula/verification-output-incomplete
                         {:shortfall :process/output-bounded
                          :stdout-bytes-seen (:stdout-bytes-seen result)
                          :stderr-bytes-seen (:stderr-bytes-seen result)
                          :stdout-truncated? (:stdout-truncated? result)
                          :stderr-truncated? (:stderr-truncated? result)
                          :drain-timeout? (:drain-timeout? result)
                          :sandbox sandbox})

                  :else
                  (r/ok (assoc result :sandbox sandbox))))
              (catch Throwable throwable
                (r/err :formula/verification-process-failed
                       {:message (ex-message throwable)
                        :data (ex-data throwable)})))))))))

(defn bubblewrap-process
  "Create fixed production bubblewrap adapter; custom binary is an explicit test seam.

   `containment` is an IContainment adapter; :containment false opts out of hard
   descendant bounds, which is only legitimate for tests and probes. Omitting it
   (or passing nil) uses the default systemd user scope. A request that REQUIRES
   :sandbox/cgroup on an opted-out adapter is refused by the capability gate
   rather than silently downgraded."
  ([] (bubblewrap-process {}))
  ([{:keys [binary allow-custom-binary? containment]
     :or {binary default-bubblewrap-binary
          allow-custom-binary? false}}]
   (when (and (not= binary default-bubblewrap-binary)
              (not allow-custom-binary?))
     (throw (ex-info "custom bubblewrap binary is disabled"
                     {:binary binary})))
   (->BubblewrapVerificationProcess
    binary
    (delay (probe-bubblewrap binary))
    (delay (if (false? containment)
             nil
             (or containment (containment/systemd-user-scope)))))))

(defn execute!
  "Validate and capability-gate a request before invoking process port.

   The shortfall names the capability that is actually missing, so a caller who
   asked for :sandbox/cgroup learns that containment is what the host lacks
   rather than being told the OS sandbox is absent."
  [process request]
  (if-not (satisfies? IVerificationProcess process)
    (r/err :formula/verification-process-invalid
           {:process-type (some-> process class str)})
    (let [validated (validate-request request)]
      (if (r/err? validated)
        validated
        (let [report (process-capabilities process)
              missing (set/difference
                       (:required-capabilities (:ok validated))
                       (:provided report))]
          (if (seq missing)
            (r/err :formula/verification-capability-shortfall
                   {:shortfall (if (contains? missing
                                              containment/containment-capability)
                                 containment/containment-capability
                                 sandbox-capability)
                    :required-capabilities
                    (:required-capabilities (:ok validated))
                    :missing-capabilities missing
                    :capability-evidence report})
            (run-verification! process (:ok validated))))))))