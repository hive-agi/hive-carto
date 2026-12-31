;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.formulas.verification
  "Isolated materialization and verification ports for formula patches."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-dsl.result :as r]
            [hive-carto.artisan.carto.kernel.patch :as patch]
            [hive-carto.cartography.config :as carto-config]
            [hive-carto.cartography.formulas.verification-process :as verification-process]
            [malli.core :as m]
            [clojure.walk :as walk]
            [hive-carto.cartography.formulas.classpath :as cp]
            [hive-carto.cartography.formulas.classpath-tools-deps :as ctd]
            [hive-carto.cartography.formulas.invocation :as invocation])
  (:import [java.io File]
           [java.nio.charset StandardCharsets]
           [java.nio.file FileVisitOption Files LinkOption Path Paths StandardOpenOption]
           [java.nio.file.attribute FileAttribute]
           [java.security MessageDigest]
[java.nio.channels Channels]))

(def temp-prefix
  "hive-formula-verify-")

(def marker-name
  ".hive-formula-verification.edn")

(def output-channel-directory-names
  {:target-verification "target-output"
   :tool-verification "tool-output"})

(def role-rank
  {:port 0
   :value-objects 1
   :adapter 2
   :pipeline 3
   :boundary 4
   :model 5
   :test 6})

(def default-process-output-limit-bytes
  65536)

(def sandbox-jvm-options
  [(str "-Xmx"
        (:jvm-max-heap verification-process/process-resource-limits))
   (str "-XX:MaxMetaspaceSize="
        (:jvm-max-metaspace
         verification-process/process-resource-limits))
   (str "-XX:MaxDirectMemorySize="
        (:jvm-max-direct-memory
         verification-process/process-resource-limits))
   (str "-Xss"
        (:jvm-thread-stack verification-process/process-resource-limits))
   (str "-XX:ActiveProcessorCount="
        (:jvm-active-processors
         verification-process/process-resource-limits))
   "-XX:+ExitOnOutOfMemoryError"])

(def ^:private default-verification-process
  (verification-process/bubblewrap-process))

(def WorkerResponse
  [:or
   [:map {:closed true}
    [:ok [:fn map?]]]
   [:map {:closed true}
    [:error :keyword]
    [:detail
     [:map {:closed true}
      [:class :string]
      [:message [:maybe :string]]]]]])

(defn- path-of
  [s]
  (Paths/get (str s) (make-array String 0)))

(defn- normalized-absolute
  [path]
  (-> (path-of path) .toAbsolutePath .normalize))

(defn- safe-relative-path!
  [file]
  (when (or (not (string? file)) (str/blank? file))
    (throw (ex-info "blank materialization path" {:file file})))
  (let [path (.normalize (path-of file))
        first-part (when (pos? (.getNameCount path))
                     (str (.getName path 0)))]
    (when (or (.isAbsolute path)
              (zero? (.getNameCount path))
              (= "." (str path))
              (= ".." first-part))
      (throw (ex-info "unsafe materialization path" {:file file})))
    path))

(defn canonical-file
  "Normalize a safe project-relative file path."
  [file]
  (-> (safe-relative-path! file) str (str/replace "\\" "/")))

(defn file-anchor
  "Canonical coverage anchor for a file-only patch operation."
  [file]
  (str "file:" (canonical-file file)))

(defn changed-anchors
  "Canonical string anchors: qualified name when present, otherwise file:path."
  [p]
  (into #{}
        (keep (fn [op]
                (let [raw-qn (or (get-in op [:target :qn]) (:qn op))]
                  (or (when (and (some? raw-qn) (not (string? raw-qn)))
                        (str raw-qn))
                      (some-> (patch/op-qn op) str not-empty)
                      (some-> (patch/op-file op) file-anchor)))))
        (patch/flatten-patch p)))

(defn- namespace-relative-path
  [ns-name extension]
  (path-of
   (str (-> ns-name
            str
            (str/replace "." "/")
            (str/replace "-" "_"))
        "." extension)))

(defn- extension
  [file]
  (some-> (re-find #"\.([^.]+)$" file) second))

(defn- classpath-root-relative!
  [relative ns-name]
  (let [ext (extension (str relative))
        suffix (namespace-relative-path ns-name ext)
        file-count (.getNameCount relative)
        suffix-count (.getNameCount suffix)]
    (when-not (and ext (.endsWith relative suffix))
      (throw (ex-info "namespace does not match materialized path"
                      {:file (str relative) :ns ns-name})))
    (if (= file-count suffix-count)
      ""
      (str (.subpath relative 0 (- file-count suffix-count))))))

(defn materialization-plan
  "Validate a greenfield delta and return ordered isolated-write data."
  [{:keys [delta patch]}]
  (try
    (if-not (= :greenfield (:mode delta))
      (r/err :formula/materialize-mode {:mode (:mode delta)})
      (let [files
            (->> (:ops delta)
                 (filter #(= :create-ns (:op %)))
                 (map (fn [{:keys [file ns source role slot]}]
                        (let [relative (safe-relative-path! file)]
                          {:file (canonical-file file)
                           :relative (str relative)
                           :ns (str ns)
                           :source source
                           :role role
                           :slot slot
                           :anchor (file-anchor file)
                           :classpath-root
                           (classpath-root-relative! relative ns)})))
                 (sort-by (juxt #(get role-rank (:role %) 99) :file))
                 vec)]
        (r/ok {:files files
               :changed-anchors (changed-anchors patch)})))
    (catch Throwable throwable
      (r/err :formula/materialize-invalid
             {:message (ex-message throwable)
              :data (ex-data throwable)}))))

(defn- create-temp-root!
  []
  (Files/createTempDirectory temp-prefix (make-array FileAttribute 0)))

(defn- write-file!
  [^Path path content]
  (when-let [parent (.getParent path)]
    (Files/createDirectories parent (make-array FileAttribute 0)))
  (Files/writeString
   path content StandardCharsets/UTF_8
   (into-array StandardOpenOption
               [StandardOpenOption/CREATE
                StandardOpenOption/TRUNCATE_EXISTING
                StandardOpenOption/WRITE]))
  path)

(defn- delete-tree!
  [^Path root]
  (with-open [paths (Files/walk root (make-array FileVisitOption 0))]
    (doseq [^Path path (reverse (sort-by #(.getNameCount ^Path %)
                                         (iterator-seq (.iterator paths))))]
      (Files/deleteIfExists path)))
  true)

(defn- resolve-scope-root!
  [scope]
  (when (or (not (string? scope)) (str/blank? scope))
    (throw (ex-info "post verification requires an explicit scope"
                    {:scope scope})))
  (let [raw (path-of scope)
        project-dir (if (.isAbsolute raw)
                      scope
                      (:project-dir (carto-config/resolve-scan-scope scope)))]
    (when-not project-dir
      (throw (ex-info "scope has no project directory" {:scope scope})))
    (.toRealPath (path-of project-dir) (make-array LinkOption 0))))

(defn- read-bytes
  [path]
  (Files/readAllBytes (path-of path)))

(def default-effects
  {:create-temp-root! #'create-temp-root!
   :write-file! #'write-file!
   :read-file slurp
   :read-source #'read-bytes
   :delete-tree! #'delete-tree!
   :resolve-scope-root! #'resolve-scope-root!})

(defn materialize!
  "Write a validated greenfield plan beneath a fresh owned temp root."
  ([input] (materialize! input default-effects))
  ([input effects]
   (let [effects (merge default-effects effects)
         plan (materialization-plan input)]
     (if (r/err? plan)
       plan
       (let [root ((:create-temp-root! effects))
             token (str (random-uuid))
             marker (.resolve ^Path root marker-name)]
         (try
           ((:write-file! effects) marker (pr-str {:token token}))
           (let [output-roots
                 (into {}
                       (map (fn [[runner-key directory-name]]
                              (let [path (.resolve ^Path root directory-name)]
                                (Files/createDirectories
                                 path
                                 (make-array FileAttribute 0))
                                [runner-key (str path)])))
                       output-channel-directory-names)
                 files
                 (mapv (fn [{:keys [relative] :as file}]
                         (let [path (.normalize (.resolve ^Path root relative))]
                           (when-not (.startsWith path root)
                             (throw (ex-info "materialized path escaped temp root"
                                             {:path (str path)})))
                           ((:write-file! effects) path (:source file))
                           (-> file
                               (dissoc :source :relative)
                               (assoc :path (str path)))))
                       (get-in plan [:ok :files]))
                 classpath-roots
                 (->> (get-in plan [:ok :files])
                      (map :classpath-root)
                      distinct
                      (mapv #(str (.normalize (.resolve ^Path root %)))))]
             (r/ok {:root (str root)
                    :output-roots output-roots
                    :token token
                    :marker (str marker)
                    :scope (:scope input)
                    :files files
                    :classpath-roots classpath-roots
                    :changed-anchors (get-in plan [:ok :changed-anchors])}))
           (catch Throwable throwable
             (try ((:delete-tree! effects) root) (catch Throwable _ nil))
             (r/err :formula/materialize-failed
                    {:message (ex-message throwable)
                     :data (ex-data throwable)}))))))))

(defn cleanup!
  "Delete only a direct child of the temp directory owned by this session."
  ([session] (cleanup! session default-effects))
  ([{:keys [root token marker]} effects]
   (let [effects (merge default-effects effects)]
     (try
       (let [root-path (normalized-absolute root)
             temp-parent (normalized-absolute (System/getProperty "java.io.tmpdir"))
             root-name (some-> root-path .getFileName str)
             expected-marker (.resolve root-path marker-name)
             supplied-marker (normalized-absolute marker)
             owned-path? (and (= temp-parent (.getParent root-path))
                              (str/starts-with? root-name temp-prefix)
                              (= expected-marker supplied-marker))]
         (if-not owned-path?
           (r/err :formula/cleanup-refused {:root root})
           (let [marker-data
                 (edn/read-string ((:read-file effects) (str expected-marker)))]
             (if (= token (:token marker-data))
               (do ((:delete-tree! effects) root-path)
                   (r/ok {:cleaned? true}))
               (r/err :formula/cleanup-refused {:root root})))))
       (catch Throwable throwable
         (r/err :formula/cleanup-failed
                {:root root :message (ex-message throwable)}))))))

(def ^:private byte-array-class
  (class (byte-array 0)))

(defn- content-bytes
  [content]
  (cond
    (string? content) (.getBytes ^String content StandardCharsets/UTF_8)
    (instance? byte-array-class content) content
    :else (throw (ex-info "source reader must return bytes or text"
                          {:type (some-> content class .getName)}))))

(defn- sha256
  [content]
  (let [digest (.digest (MessageDigest/getInstance "SHA-256")
                        ^bytes (content-bytes content))]
    (apply str (map #(format "%02x" (bit-and 0xff %)) digest))))

(defn- scoped-real-path!
  [^Path root file]
  (let [raw (path-of file)
        candidate (if (.isAbsolute raw) raw (.resolve root raw))
        real (.toRealPath candidate (make-array LinkOption 0))]
    (when-not (.startsWith real root)
      (throw (ex-info "applied file is outside scope"
                      {:file file :scope-root (str root)})))
    real))

(defn materialize-applied!
  "Validate and isolate exact post-apply bytes from :files-changed."
  ([input] (materialize-applied! input default-effects))
  ([input effects]
   (let [effects (merge default-effects effects)
         plan (materialization-plan input)]
     (if (r/err? plan)
       plan
       (try
         (let [scope-root ^Path ((:resolve-scope-root! effects) (:scope input))
               changed (get-in input [:evidence :apply-result :files-changed])]
           (when-not (seq changed)
             (throw (ex-info "post verification has no applied files"
                             {:scope (:scope input)})))
           (let [actual-paths (into #{} (map #(scoped-real-path! scope-root %)) changed)
                 planned-files (get-in plan [:ok :files])
                 expected-paths
                 (into #{}
                       (map #(scoped-real-path! scope-root (:relative %)))
                       planned-files)]
             (when-not (= expected-paths actual-paths)
               (throw (ex-info "applied files differ from the formula plan"
                               {:expected (into #{} (map str) expected-paths)
                                :actual (into #{} (map str) actual-paths)})))
             (let [actual-by-file
                   (into {}
                         (map (fn [{:keys [file relative]}]
                                [file ((:read-source effects)
                                       (str (scoped-real-path!
                                             scope-root relative)))]))
                         planned-files)
                   hashes
                   (mapv (fn [{:keys [file source]}]
                           {:file file
                            :planned (sha256 source)
                            :applied (sha256 (get actual-by-file file))})
                         planned-files)
                   drift (filterv #(not= (:planned %) (:applied %)) hashes)]
               (if (seq drift)
                 (r/err :formula/post-source-drift
                        {:scope (:scope input) :files drift})
                 (let [actual-delta
                       (update (:delta input) :ops
                               (fn [ops]
                                 (mapv (fn [op]
                                         (if-let [source
                                                  (and (= :create-ns (:op op))
                                                       (get actual-by-file
                                                            (canonical-file
                                                             (:file op))))]
                                           (assoc op :source
                                                  (String. ^bytes (content-bytes source)
                                                           StandardCharsets/UTF_8))
                                           op))
                                       ops)))
                       result (materialize! (assoc input :delta actual-delta)
                                            effects)]
                   (if (r/ok? result)
                     (update result :ok assoc
                             :phase :post
                             :project-root (str scope-root)
                             :source-hashes hashes)
                     result))))))
         (catch Throwable throwable
           (r/err :formula/post-materialize-unavailable
                  {:message (ex-message throwable)
                   :data (ex-data throwable)})))))))

(def target-worker-resource
  "hive_carto/cartography/formulas/verification_target_worker.clj")

(defn- install-target-worker!
  [{:keys [root]}]
  (let [control-root (.resolve (path-of root) "target-worker")
        destination (.resolve control-root target-worker-resource)
        resource (io/resource target-worker-resource)]
    (when-not resource
      (throw (ex-info "target worker resource is unavailable"
                      {:resource target-worker-resource})))
    (write-file! destination (slurp resource))
    (str control-root)))

(defn- classpath-entries
  [classpath base]
  (let [base (normalized-absolute base)]
    (->> (str/split (or classpath "")
                    (re-pattern
                     (java.util.regex.Pattern/quote File/pathSeparator)))
         (remove str/blank?)
         (map (fn [entry]
                (let [path (path-of entry)
                      absolute (if (.isAbsolute path)
                                 (.normalize path)
                                 (.normalize (.resolve base path)))]
                  (when (Files/exists absolute
                                      (make-array LinkOption 0))
                    (str (.toRealPath absolute
                                      (make-array LinkOption 0)))))))
         (remove nil?)
         distinct
         vec)))

(def ^:private argv-mount-roles
  "Mount roles that are named in the compiled argv, so they must appear in the
   process request's mount manifest."
  #{:java :classpath :cwd :session})

(def ^:private manifest-mount-roles
  "Mount roles that become rows of the process request's read-only manifest.

   The boundary requires the manifest to equal the argv's path tokens EXACTLY:
   the executable plus each classpath entry. The session directory (`:session`,
   and `:cwd` when the worker runs in it) is the owned root, which the boundary
   mounts itself as the writable session and REFUSES as a read-only row, so a
   projection whose roles are only `:session`/`:cwd` is not a manifest row. A
   session host that is ALSO a classpath entry keeps its row, because then the
   argv names it."
  #{:java :classpath})

(defn- external-provenance
  "External classpath provenance for one runner role."
  [runner-key]
  (if (= :target-verification runner-key) :target-classpath :tool-classpath))

(defn- worker-java
  "The absolute, canonical Java executable this process runs on."
  []
  (str (.toRealPath
        (path-of (str (io/file (System/getProperty "java.home") "bin" "java")))
        (make-array LinkOption 0))))

(defn- owned-classpath-entries
  "`:session` classpath entries for the owned `roots`, dropping anything that
   resolves outside the session or does not exist."
  [session roots]
  (let [root (normalized-absolute (:root session))
        base (or (:root session) (System/getProperty "user.dir"))]
    (->> roots
         (mapcat #(classpath-entries % base))
         (filter (fn [path] (.startsWith (normalized-absolute path) root)))
         distinct
         (mapv (fn [path] {:path path :provenance :session})))))

(defn- target-classpath-entries
  "Target classpath entries, each bound to the provenance that justifies
   mounting it.

   When the resolution carries a trusted resolver's evidence, the resolver's
   own entries ARE the classpath (`:classpath` is then only a redundant
   string), so they are reused through `invocation/evidence-entries`, which
   fails closed on a class it has no mount reason for and on an unclean path.
   A classpath that carries no evidence has no provenance to reuse, so each
   entry is classified positionally — the rule the argv scan used — and the
   answer says `:positional`, leaving the un-migrated source visible instead of
   silently assumed.

   `:status` is read as it stands: an entry list with NO status is evidence we
   cannot vouch for, so it is `:positional`, never `:resolved`. Defaulting it to
   :resolved would treat an unclassified classpath as trusted, which is the
   opposite of failing closed."
  [classpath base]
  (let [evidence (:entries classpath)]
    (if (seq evidence)
      (let [bridged (invocation/evidence-entries
                     {:status (:status classpath :positional)
                      :entries evidence})]
        (if (r/err? bridged)
          (r/err :formula/classpath-provenance-unmapped
                 {:reasons (:reasons bridged)})
          (r/ok {:source (if (= :resolved (:status classpath))
                           :evidence
                           :positional)
                 :entries (:ok bridged)})))
      (r/ok {:source :positional
             :entries (mapv (fn [path] {:path path :provenance :target-project})
                            (classpath-entries (:classpath classpath) base))}))))

(def ^:private worker-control-directory
  "Session subdirectory the installed target worker lives in."
  "target-worker")

(defn- invocation-mount
  "Project one MountProjection into the process boundary's mount vocabulary.

   The boundary's `VerificationMount` knows only `:java-runtime`,
   `:materialized-source`, `:worker-control`, `:target-classpath` and
   `:tool-classpath` — it has no `:session` reason — so a host the projection
   calls `:session` is emitted by WHAT IT IS. Everything the session serves is
   inside the owned root, which is exactly what the boundary's owned-provenance
   check requires, and the installed worker is control rather than source."
  [runner-key {:keys [host provenance roles]}]
  (let [owned (fn [] (if (str/includes? host worker-control-directory)
                       :worker-control
                       :materialized-source))]
    (cond
      (contains? roles :java) {:path host :provenance :java-runtime}
      (or (contains? roles :session) (contains? roles :cwd))
      {:path host :provenance (owned)}
      (contains? roles :classpath)
      {:path host :provenance (case provenance
                                :session (owned)
                                (external-provenance runner-key))})))

(defn- worker-invocation
  "A closed JavaInvocation for one worker run, or the constructor's refusal.

   Only the modelled subset is ever passed: the executable is this JVM's own
   canonical java, the options are `sandbox-jvm-options`, the classpath
   entries are already provenance-bound, and the request/response are LOGICAL
   paths under the session directory. Every unmodelled launch form is refused
   by the constructor rather than papered over.

   `:capabilities` is DERIVED from the request (`:network` when the caller
   asked for it), never hardcoded: a capability the invocation does not declare
   is a capability the adapter will not grant, and it must survive into the
   process request's `:required-capabilities` or the plan and the process
   boundary would disagree."
  [session {:keys [main request response classpath capabilities]}]
  (invocation/java-invocation
   {:java (worker-java)
    :jvm-opts sandbox-jvm-options
    :classpath classpath
    :main {:mode :clojure-main :ns (symbol (name main))}
    :request request
    :response response
    :cwd {:path (str (:root session)) :provenance :session}
    :capabilities (or capabilities #{})}))

(defn- compile-worker-command
  "Compile an invocation spec into the process boundary's
   `{:command :read-only-mounts :plan}`.

   The :identity adapter keeps host paths and lets the process boundary rewrite
   the owned ones; the mount manifest is derived from the SAME projection the
   argv came from, so the two cannot disagree. `:cwd`/`:owned-root` come from
   the plan rather than being re-read from the session, which is the whole
   point of compiling them together.

   `:source` records how the target classpath was classified (`:evidence` or
   `:positional`) so a caller can see the un-migrated case. A mount whose roles
   are all outside `argv-mount-roles` is a REFUSAL, not a filtered-out row: a
   projection the boundary cannot express must be named."
  [invocation-spec runner-key session source]
  (let [full (worker-invocation session invocation-spec)]
    (if (r/err? full)
      full
      (let [plan (invocation/project (:ok full) :identity (:root session))]
        (if (r/err? plan)
          (r/err :formula/worker-invocation-invalid
                 {:reasons (:reasons plan) :adapter :identity})
          (let [{:keys [argv mounts]} (:ok plan)
                _ (doseq [mount mounts]
                    (when-not (some argv-mount-roles (:roles mount))
                      (throw (ex-info "mount role has no argv counterpart"
                                      {:roles (:roles mount)
                                       :mount mount}))))
                rows (into []
                           (comp (filter #(some manifest-mount-roles (:roles %)))
                                 ;; the owned root is the boundary's own mount
                                 (remove #(= (str (:root session)) (:host %)))
                                 (map #(invocation-mount runner-key %)))
                           mounts)]
            (r/ok {:invocation (:ok full)
                   :command argv
                   :read-only-mounts rows
                   :plan (assoc (:ok plan) :source source)})))))))

(defn- request-capabilities
  "The capabilities the process boundary must be asked for, given a session and
   the plan its argv was compiled from.

   The boundary models exactly one required capability, `:sandbox/os`, so a
   plan that asked for `:network` cannot be honoured: answering `#{:sandbox/os}`
   alone would leave the plan saying the sandbox may reach the network while the
   process unshares it. That disagreement is REFUSED here rather than papered
   over, and the refusal names the capability."
  [session plan]
  (let [declared (set (:capabilities plan))
        unsupported (disj declared :sandbox/os)]
    (when (seq unsupported)
      (throw (ex-info "invocation requires capabilities the process boundary cannot grant"
                      {:capabilities (vec (sort unsupported))
                       :root (str (:root session))})))
    #{:sandbox/os}))

(defn- logical-output-path
  "The LOGICAL path of `filename` in `runner-key`'s output channel, derived from
   the session's ACTUAL `:output-roots` rather than assumed.

   The request and response are named logically, so they must be reachable under
   the session mount, which is the session root. An output root that is not a
   descendant of it cannot be named logically at all — joining it would either
   escape the session or silently point at nothing — so that is a refusal, not a
   guess. Returns `(r/ok \"<relative-dir>/<filename>\")`."
  [session runner-key filename]
  (let [root (normalized-absolute (:root session))
        output (some-> (get-in session [:output-roots runner-key])
                       normalized-absolute)]
    (cond
      (nil? output)
      (r/err :formula/output-channel-unavailable {:runner-key runner-key})

      (not (.startsWith output root))
      (r/err :formula/output-channel-outside-session
             {:runner-key runner-key
              :output-root (str output)
              :session-root (str root)})

      (= output root)
      (r/ok filename)

      :else
      (r/ok (str (.relativize root output) "/" filename)))))

(defn- execution-session-files
  [session view]
  (mapv (fn [file]
          (update file
                  :path
                  #(verification-process/project-owned-path view %)))
        (:files session)))

(defn- restore-session-paths
  [session view value]
  (let [guest-files (execution-session-files session view)
        guest->host
        (into {}
              (map (fn [[guest host]]
                     [(:path guest) (:path host)]))
              (map vector guest-files (:files session)))]
    (walk/postwalk
     (fn [node]
       (if (string? node)
         (get guest->host node node)
         node))
     value)))

(defn- session-output-path
  [view filename]
  (.resolve (path-of (:host-output view)) filename))

(defn- worker-context
  [session runner-key]
  (let [output-root (get-in session [:output-roots runner-key])]
    (when-not output-root
      (throw (ex-info "verification output channel is unavailable"
                      {:runner-key runner-key})))
    (assoc session :output-root output-root)))

(defn- selected-verification-process
  [opts]
  (let [unsupported
        (into #{}
              (filter #(contains? opts %))
              [:worker-process-runner :target-process-runner])]
    (when (seq unsupported)
      (throw (ex-info "direct verification process runners are unsupported"
                      {:unsupported-options unsupported})))
    (or (:verification-process opts) default-verification-process)))

(defn- worker-execution-view
  [session opts runner-key]
  (let [context (worker-context session runner-key)
        view (verification-process/execution-view
              (selected-verification-process opts)
              context)]
    (when-not (m/validate verification-process/ExecutionView view)
      (throw (ex-info "verification process returned an invalid execution view"
                      {:explain
                       (m/explain verification-process/ExecutionView view)})))
    view))

(defn- verification-request
  "The closed process request for one compiled invocation.

   `compiled` is `{:command :read-only-mounts :plan}` from
   `compile-worker-command`. `:cwd` and `:owned-root` are read from the PLAN, so
   the request and the argv describe the same working directory instead of
   each re-deriving one.

   A `:network` capability the invocation declared must survive into
   `:required-capabilities`, or the plan said the sandbox may reach the network
   while the process boundary would still unshare it — the one disagreement
   compiling them together exists to prevent."
  [session {:keys [invocation read-only-mounts plan]}
   {:keys [timeout-ms stdout-limit-bytes stderr-limit-bytes]
    :or {timeout-ms 120000
         stdout-limit-bytes default-process-output-limit-bytes
         stderr-limit-bytes default-process-output-limit-bytes}}
   runner-key]
  {:invocation invocation
   :cwd (or (:cwd plan) (str (:root session)))
   :owned-root (str (:root session))
   :writable-output-root (get-in session [:output-roots runner-key])
   :ownership-marker (:marker session)
   :ownership-token (:token session)
   :read-only-mounts read-only-mounts
   :timeout-ms timeout-ms
   :stdout-limit-bytes stdout-limit-bytes
   :stderr-limit-bytes stderr-limit-bytes
   :required-capabilities (request-capabilities session plan)})

(defn- execute-worker-process!
  [session compiled opts runner-key]
  (verification-process/execute!
   (selected-verification-process opts)
   (verification-request session compiled opts runner-key)))

(defn- captured-output
  [process-result]
  (or (:output process-result)
      {:stdout (:stdout process-result)
       :stderr (:stderr process-result)
       :stdout-truncated? (:stdout-truncated? process-result)
       :stderr-truncated? (:stderr-truncated? process-result)}))

(defn- read-worker-response!
  [^Path response-path]
  (when (or (Files/isSymbolicLink response-path)
            (not (Files/isRegularFile
                  response-path
                  (into-array LinkOption [LinkOption/NOFOLLOW_LINKS]))))
    (throw (ex-info "worker response is not an owned regular file"
                    {:path (str response-path)})))
  (let [links
        (try
          (long (Files/getAttribute
                 response-path
                 "unix:nlink"
                 (into-array LinkOption [LinkOption/NOFOLLOW_LINKS])))
          (catch UnsupportedOperationException _ 1))]
    (when (> links 1)
      (throw (ex-info "worker response is hard-linked"
                      {:path (str response-path)}))))
  (with-open [channel
              (Files/newByteChannel
               response-path
               (into #{} [StandardOpenOption/READ LinkOption/NOFOLLOW_LINKS])
               (make-array FileAttribute 0))
              input (Channels/newInputStream channel)]
    (let [bytes (.readNBytes input 1048577)]
      (when (> (alength bytes) 1048576)
        (throw (ex-info "worker response exceeds byte limit"
                        {:path (str response-path)
                         :limit-bytes 1048576})))
      (let [response
            (edn/read-string
             (String. bytes StandardCharsets/UTF_8))]
        (when-not (m/validate WorkerResponse response)
          (throw (ex-info "worker response violates closed schema"
                          {:path (str response-path)
                           :explain (m/explain WorkerResponse response)})))
        response))))

(defn- first-entry-per-path
  "Keep the FIRST classpath entry for each host path, in order.

   A JVM resolves a class from the first classpath entry that has it, so a
   repeated path is dead weight: the classpath the argv used to join applied
   `distinct` for exactly this reason. Without it the same jar reached from two
   groups (this process's tool classpath and a target classpath that shares
   it, the ordinary case when a test hands in `java.class.path`) carries two
   provenances, which the projection refuses as an ambiguous mount. The
   earlier group decides the provenance, matching the position that decides
   class resolution."
  [entries]
  (let [seen (volatile! #{})]
    (into []
          (filter (fn [{:keys [path]}]
                    (when-not (contains? @seen path)
                      (vswap! seen conj path)
                      true)))
          entries)))

(defn target-java-command
  "Compile the target worker's launch from a closed JavaInvocation.

   `evidence` is the WHOLE classpath resolution (`{:status :entries
   :classpath :project-root}`), passed through intact: destructuring it would
   hand `target-classpath-entries` a bare classpath string and silently lose
   every entry's provenance. Target entries keep the provenance their
   resolution carries; the session's own materialized roots and the installed
   worker are :session. The request sits at the session root and the response
   in the target output channel, both named LOGICALLY — the response path is
   DERIVED from the session's real `:output-roots`, so a channel that is not
   under the session root is a refusal rather than an assumed layout."
  [{:keys [classpath-roots] :as session}
   evidence
   worker-root]
  (let [target-base (or (:project-root evidence) (System/getProperty "user.dir"))
        classpath-result (target-classpath-entries evidence target-base)
        response (logical-output-path session :target-verification
                                      "target-response.edn")]
    (cond
      (r/err? classpath-result) classpath-result
      (r/err? response) response
      :else
      (compile-worker-command
       {:main 'hive-carto.cartography.formulas.verification-target-worker
        :request "target-request.edn"
        :response (:ok response)
        :classpath (first-entry-per-path
                    (into (owned-classpath-entries
                           session (concat classpath-roots [worker-root]))
                          (:entries (:ok classpath-result))))}
       :target-verification
       session
       (:source (:ok classpath-result))))))

(defn- run-target-worker!
  [session classpath {:keys [timeout-ms]
                      :or {timeout-ms 120000}
                      :as opts}]
  (try
    (let [view (worker-execution-view
                session opts :target-verification)
          worker-root (install-target-worker! session)
          request-path (.resolve (path-of (:root session)) "target-request.edn")
          response-path (session-output-path view "target-response.edn")
          _ (write-file! request-path
                         (pr-str {:files
                                  (execution-session-files session view)}))
          process-outcome
          (let [compiled (target-java-command session classpath worker-root)]
            (if (r/err? compiled)
              compiled
              (execute-worker-process! session (:ok compiled) opts
                                       :target-verification)))]
      (if (r/err? process-outcome)
        process-outcome
        (let [process-result (:ok process-outcome)
              output (captured-output process-result)]
          (cond
            (:timed-out? process-result)
            (r/err :formula/target-verification-timeout
                   {:timeout-ms timeout-ms :output output})

            (not= 0 (:exit process-result))
            (r/err :formula/target-worker-exit
                   {:exit (:exit process-result) :output output})

            (not (Files/exists response-path (make-array LinkOption 0)))
            (r/err :formula/target-worker-no-response
                   {:exit (:exit process-result) :output output})

            :else
            (let [response (read-worker-response! response-path)]
              (if (contains? response :ok)
                (r/ok (assoc (restore-session-paths
                              session
                              view
                              (:ok response))
                             :process-evidence (:sandbox process-result)))
                response))))))
    (catch Throwable throwable
      (r/err :formula/target-verification-failed
             {:message (ex-message throwable)
              :data (ex-data throwable)}))))

(defn- target-execution-ladder
  [target-result classpath-evidence]
  (let [load-failed? (some #(not= :ok (:status %))
                           (:load-results target-result))
        tests (:tests target-result)
        test-failed? (and (:observed? tests) (= :fail (:status tests)))
        status (if (or load-failed? test-failed?) :fail :ok)]
    {:target {:source :target-classpath}
     :reports [{:rung 1
                :key :structural
                :status status
                :target {:source :target-classpath}
                :details {:load-failed? (boolean load-failed?)
                          :test-status (:status tests)
                          :classpath classpath-evidence}}]
     :highest-ok (when (= :ok status) 1)
     :all-ok (= :ok status)}))

(defn- normalize-classpath
  [value source]
  (let [value (if (r/ok? value) (:ok value) value)
        evidence (cond
                   (string? value) {:classpath value :source source}
                   (map? value) (assoc value :source (or (:source value) source))
                   :else (throw (ex-info "classpath resolver returned invalid data"
                                         {:value value})))]
    (when (str/blank? (:classpath evidence))
      (throw (ex-info "classpath resolver returned a blank classpath" {})))
    evidence))

(defn default-target-classpath-resolver
  "The production `ITargetClasspathResolver`: tools.deps `-Spath` for the
   session's own project, its root taken from the session or the Carto scope."
  []
  (ctd/tools-deps-resolver {:scope-root-fn #(str (resolve-scope-root! %))}))

(defn- gate-mode
  "Classpath gate mode of a session: :apply for post-apply verification,
   :preview otherwise."
  [session]
  (if (= :post (:phase session)) :apply :preview))

(defn trusted-classpath-evidence
  "Run `resolver` for `session` and fold its answer into the classpath
   evidence `resolve-target-classpath!` returns. Resolved Evidence carries
   :source :trusted-resolver. Shortfall Evidence, and a resolver that fails
   (misconfigured, exit, timeout, output limit, thrown), become a
   :capability-shortfall carrying the `classpath/gate` verdict, so preview
   needs review and apply is refused; neither ever yields a classpath."
  [resolver session opts]
  (let [mode (gate-mode session)
        answer (try (cp/resolve-classpath resolver session opts)
                    (catch Throwable t
                      (r/err :classpath/resolver-failed
                             {:message (ex-message t)})))]
    (cond
      (r/err? answer)
      (r/ok {:source :capability-shortfall
             :project-root (some-> (:project-root session) str)
             :shortfall :trusted-target-classpath-resolver-unavailable
             :resolver-error (select-keys answer
                                          [:error :message :reason :exit
                                           :timeout-ms :limit-bytes])
             :gate (cp/gate {:status :shortfall :shortfalls []} mode)})

      (= :resolved (get-in answer [:ok :status]))
      (r/ok (normalize-classpath (assoc (:ok answer) :source :trusted-resolver)
                                 :trusted-resolver))

      :else
      (let [evidence (:ok answer)]
        (r/ok {:source :capability-shortfall
               :project-root (:project-root evidence)
               :shortfall :trusted-target-classpath-evidence-shortfall
               :evidence (dissoc evidence :classpath)
               :gate (cp/gate evidence mode)})))))

(defn resolve-target-classpath!
  "Resolve target dependencies only through explicit or trusted injected evidence.
   With neither, the trusted resolver (`:classpath-resolver`, an
   `ITargetClasspathResolver`, default `default-target-classpath-resolver`)
   derives it from the session's own project; a shortfall stays explicit."
  ([session] (resolve-target-classpath! session {}))
  ([session {:keys [target-classpath-resolver target-classpath project-root
                    classpath-resolver]
             :as opts}]
   (try
     (cond
       target-classpath-resolver
       (let [resolved (target-classpath-resolver session opts)]
         (if (r/err? resolved)
           resolved
           (r/ok (normalize-classpath resolved :injected))))

       target-classpath
       (r/ok
        (normalize-classpath
         (cond-> {:classpath target-classpath
                  :source :explicit}
           project-root
           (assoc :project-root
                  (str (normalized-absolute project-root))))
         :explicit))

       :else
       (trusted-classpath-evidence
        (or classpath-resolver (default-target-classpath-resolver))
        session
        opts))
     (catch Throwable throwable
       (r/err :formula/classpath-resolution-failed
              {:message (ex-message throwable)
               :data (ex-data throwable)})))))

(defn java-command
  "Compile the tool worker's launch from a closed JavaInvocation.

   `evidence` is the WHOLE classpath resolution, passed through intact —
   destructuring it would hand `target-classpath-entries` a bare classpath
   string and silently lose every entry's provenance. This process's own tool
   classpath is :host-runtime, not session source: it is not under the owned
   root, so the boundary must mount it as an external tool classpath. Target
   entries keep the provenance their resolution carries and are positioned
   AFTER the host entries so a shadowed class still loses to the tool's own.
   The response path is DERIVED from the session's real `:output-roots`."
  [{:keys [classpath-roots] :as session}
   evidence
   _view]
  (let [host-base (System/getProperty "user.dir")
        target-base (or (:project-root evidence) host-base)
        classpath-result (target-classpath-entries evidence target-base)
        response (logical-output-path session :tool-verification "response.edn")]
    (cond
      (r/err? classpath-result) classpath-result
      (r/err? response) response
      :else
      (compile-worker-command
       {:main 'hive-carto.cartography.formulas.verification-worker
        :request "request.edn"
        :response (:ok response)
        :classpath (first-entry-per-path
                    (into (owned-classpath-entries session classpath-roots)
                          (concat
                           (mapv (fn [path] {:path path :provenance :host-runtime})
                                 (classpath-entries
                                  (System/getProperty "java.class.path")
                                  host-base))
                           (:entries (:ok classpath-result)))))}
       :tool-verification
       session
       (:source (:ok classpath-result))))))

(defn run-worker!
  "Run target-only execution plus verifier ladders in sandboxed fresh JVMs."
  ([session] (run-worker! session {}))
  ([session {:keys [worker-runner timeout-ms ladder-opts]
             :or {timeout-ms 120000}
             :as opts}]
   (if worker-runner
     (worker-runner session {:timeout-ms timeout-ms
                             :ladder-opts ladder-opts})
     (let [classpath-result (resolve-target-classpath! session opts)]
       (if (r/err? classpath-result)
         classpath-result
         (let [classpath (:ok classpath-result)]
           (if (:shortfall classpath)
             (r/err :formula/target-classpath-unresolved
                    {:evidence (dissoc classpath :classpath)})
             (let [target-result (run-target-worker! session classpath opts)]
               (if (r/err? target-result)
                 target-result
                 (try
                   (let [view (worker-execution-view
                               session opts :tool-verification)
                         classpath-evidence (dissoc classpath :classpath)
                         request-path (.resolve (path-of (:root session))
                                                "request.edn")
                         response-path (session-output-path
                                        view
                                        "response.edn")
                         request {:files (execution-session-files session view)
                                  :ladder-opts ladder-opts
                                  :classpath-evidence classpath-evidence}
                         _ (write-file! request-path (pr-str request))
                         process-outcome
                         (let [compiled (java-command session classpath view)]
                           (if (r/err? compiled)
                             compiled
                             (execute-worker-process! session (:ok compiled) opts
                                                      :tool-verification)))]
                     (if (r/err? process-outcome)
                       process-outcome
                       (let [process-result (:ok process-outcome)
                             output (captured-output process-result)]
                         (cond
                           (:timed-out? process-result)
                           (r/err :formula/verification-timeout
                                  {:timeout-ms timeout-ms
                                   :output output})

                           (not= 0 (:exit process-result))
                           (r/err :formula/verification-worker-exit
                                  {:exit (:exit process-result)
                                   :output output})

                           (not (Files/exists response-path
                                              (make-array LinkOption 0)))
                           (r/err :formula/verification-no-response
                                  {:exit (:exit process-result)
                                   :output output})

                           :else
                           (let [response
                                 (read-worker-response! response-path)]
                             (if (contains? response :ok)
                               (let [worker
                                     (restore-session-paths
                                      session
                                      view
                                      (:ok response))
                                     target (:ok target-result)
                                     execution-ladder
                                     (target-execution-ladder
                                      target
                                      classpath-evidence)]
                                 (r/ok
                                  (-> worker
                                      (assoc
                                       :classpath-evidence
                                       classpath-evidence
                                       :load-results
                                       (:load-results target)
                                       :tool-load-results
                                       (:load-results worker)
                                       :tests
                                       (:tests target)
                                       :process-evidence
                                       {:target (:process-evidence target)
                                        :tool (:sandbox process-result)})
                                      (update
                                       :ladders
                                       #(conj (vec %)
                                              execution-ladder)))))
                               response))))))
                   (catch Throwable throwable
                     (r/err :formula/verification-failed
                            {:message (ex-message throwable)
                             :data (ex-data throwable)}))))))))))))

(defn facet-coverage
  "Conservative coverage from observed emitted clojure.test execution only."
  [session worker-result]
  (let [tests (:tests worker-result)
        changed (set (:changed-anchors session))
        test-anchors (into #{}
                           (comp (filter #(= :test (:role %)))
                                 (map :anchor)
                                 (filter changed))
                           (:files session))
        observed? (:observed? tests)
        status (:status tests)]
    {:changed-qns changed
     :statuses (if observed? {:test/clojure-test status} {})
     :covered-by (if (and observed? (= :ok status))
                   {:test/clojure-test test-anchors}
                   {})
     :generative-cases 0}))

(def preview-capability-shortfall-errors
  #{:formula/target-classpath-unresolved
    :formula/verification-capability-shortfall
    :formula/verification-process-timeout
    :formula/verification-output-incomplete})

(defn- preview-shortfall-result
  [error]
  (let [evidence (select-keys
                  error
                  [:error :shortfall :evidence :capability-evidence
                   :timeout-ms :termination-evidence])
        target {:source :verification-capability}]
    (r/ok
     {:ladders
      [{:target target
        :reports
        [{:rung 1
          :key :structural
          :status :skip
          :target target
          :details evidence}]
        :highest-ok nil
        :all-ok false}]
      :load-results []
      :tests {:observed? false}
      :classpath-evidence
      {:shortfall (:error error)}
      :process-evidence
      {:shortfall evidence}})))

(defn- verify-with!
  [materializer input {:keys [effects] :as opts}]
  (let [effects (merge default-effects effects)
        materialized (materializer input effects)]
    (if (r/err? materialized)
      materialized
      (let [session (:ok materialized)
            raw-worker-result (run-worker! session opts)
            worker-result
            (if (and (not= :post (:phase session))
                     (r/err? raw-worker-result)
                     (contains? preview-capability-shortfall-errors
                                (:error raw-worker-result)))
              (preview-shortfall-result raw-worker-result)
              raw-worker-result)
            cleanup-result (cleanup! session effects)]
        (cond
          (r/err? cleanup-result)
          cleanup-result

          (r/err? worker-result)
          worker-result

          :else
          (let [worker (:ok worker-result)
                coverage (facet-coverage session worker)]
            (r/ok
             (cond->
              {:ladders (:ladders worker)
               :load-results (:load-results worker)
               :tests (:tests worker)
               :classpath-evidence (:classpath-evidence worker)
               :process-evidence (:process-evidence worker)
               :facet-coverage coverage
               :test-result {:summary (get-in worker [:tests :summary])
                             :facet-coverage coverage}
               :materialized-files
               (mapv #(select-keys % [:file :ns :role :slot :anchor])
                     (:files session))}
               (:source-hashes session)
               (assoc :source-hashes (:source-hashes session))))))))))

(defn verify!
  "Verify planned pre-apply sources in an owned isolated process."
  ([input] (verify! input {}))
  ([input opts]
   (verify-with! materialize! input opts)))

(defn verify-applied!
  "Verify exact applied sources; missing scope/files or source drift refuses."
  ([input] (verify-applied! input {}))
  ([input opts]
   (verify-with! materialize-applied! input opts)))

(defn- ports-for
  [verifier opts]
  {:materializer (fn [ctx] (verifier ctx opts))
   :ladder-runner (fn [{:keys [materialized]}]
                    (:ladders materialized))
   :test-runner (fn [{:keys [materialized]}]
                  (:test-result materialized))})

(defn pre-certifier-ports
  "Pre-certifier materializer and pure ladder/test projections."
  ([] (pre-certifier-ports {}))
  ([opts]
   (ports-for verify! opts)))

(defn post-certifier-ports
  "Post-certifier ports that read and verify exact transaction bytes."
  ([] (post-certifier-ports {}))
  ([opts]
   (ports-for verify-applied! opts)))

(defn certifier-ports
  "Handler dependency map containing distinct pre- and post-certifier ports."
  ([] (certifier-ports {}))
  ([opts]
   (let [pre (pre-certifier-ports (merge opts (:pre opts)))
         post (post-certifier-ports (merge opts (:post opts)))]
     (merge pre
            {:post-materializer (:materializer post)
             :post-ladder-runner (:ladder-runner post)
             :post-test-runner (:test-runner post)}))))
