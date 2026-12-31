;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.formulas.classpath-tools-deps
  "tools.deps adapter for the trusted target-classpath resolver.

   Implements `ITargetClasspathResolver` by running `clojure -Spath` for the
   target project and handing its output to the pure core
   (`classpath/resolve-evidence`). It never reads caller-supplied classpath
   data: the project root comes from the session (its recorded
   `:project-root`, or the Carto scope through the configured
   `:scope-root-fn`), the materialized root is the session's own `:root`, and
   every other trust root is operator configuration given to the constructor.

   The subprocess runs through a `:runner` port. The production runner
   (`process-runner`) starts the absolute executable with a CLEARED
   environment plus `classpath/scrubbed-env`, discards stderr, caps stdout at
   a byte limit and kills the process at a timeout. Symlinks are resolved
   with `real-path` before classification."
  (:require [hive-carto.cartography.formulas.classpath :as cp]
            [hive-dsl.result :as r])
  (:import [java.io ByteArrayOutputStream File InputStream]
           [java.lang ProcessBuilder$Redirect]
           [java.nio.charset StandardCharsets]
           [java.nio.file Files LinkOption Path Paths]
           [java.util.concurrent TimeUnit]))

(def default-timeout-ms
  "Longest a `clojure -Spath` run may take."
  60000)

(def default-output-limit-bytes
  "Most stdout bytes read from a `clojure -Spath` run."
  1048576)

(def candidate-executables
  "Absolute locations searched for the `clojure` executable, in order."
  ["/usr/local/bin/clojure" "/usr/bin/clojure"])

(defn- path-of
  ^Path [s]
  (Paths/get (str s) (make-array String 0)))

(defn real-path
  "Resolve `s` through symlinks. A path that does not exist resolves to its
   normalised absolute form, so the pure core still classifies it."
  [s]
  (let [p (.normalize (.toAbsolutePath (path-of s)))]
    (if (Files/exists p (make-array LinkOption 0))
      (str (.toRealPath p (make-array LinkOption 0)))
      (str p))))

(defn default-executable
  "First existing absolute `clojure` executable in `candidate-executables`."
  []
  (some #(when (Files/isExecutable (path-of %)) %) candidate-executables))

(defn- read-bounded
  "Read at most `limit` bytes of `in`; returns {:text :truncated?}."
  [^InputStream in limit]
  (let [out (ByteArrayOutputStream.)
        buf (byte-array 8192)]
    (loop [total 0]
      (let [n (.read in buf)]
        (cond
          (neg? n)
          {:text (String. (.toByteArray out) StandardCharsets/UTF_8)
           :truncated? false}

          (> (+ total n) limit)
          (do (.write out buf 0 (int (max 0 (- limit total))))
              {:text (String. (.toByteArray out) StandardCharsets/UTF_8)
               :truncated? true})

          :else
          (do (.write out buf 0 n)
              (recur (+ total n))))))))

(defn process-runner
  "Production runner port: `(fn [{:keys [argv dir env timeout-ms
   output-limit-bytes]}])` -> {:exit :stdout :timed-out? :truncated?}.
   The child sees ONLY `env` (the inherited environment is cleared). It is
   killed at `timeout-ms` or as soon as stdout passes the byte limit."
  [{:keys [argv dir env timeout-ms output-limit-bytes]}]
  (let [builder (doto (ProcessBuilder. ^java.util.List (vec argv))
                  (.directory (File. ^String dir))
                  (.redirectError ProcessBuilder$Redirect/DISCARD))
        _ (doto (.environment builder)
            (.clear)
            (.putAll ^java.util.Map env))
        process (.start builder)
        reader (future (read-bounded (.getInputStream process)
                                     output-limit-bytes))
        read (deref reader (long timeout-ms) ::timeout)
        timed-out? (= ::timeout read)]
    (when (or timed-out? (:truncated? read))
      (.destroyForcibly process))
    (let [finished? (.waitFor process 5 TimeUnit/SECONDS)]
      (when-not finished? (.destroyForcibly process))
      {:exit (when (and finished? (not timed-out?)) (.exitValue process))
       :stdout (if timed-out? "" (:text read))
       :timed-out? (or timed-out? (not finished?))
       :truncated? (boolean (and (not timed-out?) (:truncated? read)))})))

(defn- session-project-root
  "Project root owned by the session: its recorded :project-root, else the
   Carto scope through `scope-root-fn`. Never taken from caller opts."
  [session scope-root-fn]
  (or (:project-root session)
      (when (and scope-root-fn (:scope session))
        (some-> (scope-root-fn (:scope session)) str))))

(defn- trust-for
  "Trust roots: the operator configuration plus the session's own
   materialized root."
  [session {:keys [home workspace-local-roots target-source-roots]}]
  {:home home
   :materialized-roots (cond-> []
                         (:root session) (conj (real-path (:root session))))
   :target-source-roots (vec target-source-roots)
   :workspace-local-roots (vec workspace-local-roots)})

(defn- delete-tree-nofollow!
  "Delete `path` and, when it is a real directory, everything below it.
   Symlinks are removed, never followed."
  [^Path path]
  (when (and (Files/isDirectory path (into-array LinkOption
                                                 [LinkOption/NOFOLLOW_LINKS]))
             (not (Files/isSymbolicLink path)))
    (with-open [children (Files/list path)]
      (doseq [child (iterator-seq (.iterator children))]
        (delete-tree-nofollow! child))))
  (Files/deleteIfExists path))

(defn- with-project-cache-restored
  "Run `thunk`; `clojure -Spath` writes `.cpcache/` into the project
   directory whenever it can, and the CLI offers no knob to move it. A
   resolver must not mutate the target tree, so a `.cpcache` that did not
   exist before the run is removed afterwards. A pre-existing one is the
   operator's and is left alone."
  [dir thunk]
  (let [cache (when (string? dir) (.resolve (path-of dir) ".cpcache"))
        existed? (or (nil? cache)
                     (Files/exists cache (into-array LinkOption
                                                     [LinkOption/NOFOLLOW_LINKS])))]
    (try
      (thunk)
      (finally
        (when-not existed?
          (try (delete-tree-nofollow! cache)
               (catch Exception _ nil)))))))

(defn- run-spath
  "Run the `clojure -Spath` command through `runner`; a failure of the
   resolver itself is an error Result, a successful run is (r/ok stdout)."
  [runner {:keys [argv dir env]} {:keys [timeout-ms output-limit-bytes]}]
  (let [outcome (with-project-cache-restored
                  dir
                  #(try
                     (runner {:argv argv :dir dir :env env
                              :timeout-ms timeout-ms
                              :output-limit-bytes output-limit-bytes})
                     (catch Throwable t
                       {:error (ex-message t)})))]
    (cond
      (:error outcome)
      (r/err :classpath/resolver-failed {:message (:error outcome)})

      (:timed-out? outcome)
      (r/err :classpath/resolver-timeout {:timeout-ms timeout-ms})

      (:truncated? outcome)
      (r/err :classpath/resolver-output-limit
             {:limit-bytes output-limit-bytes})

      (not= 0 (:exit outcome))
      (r/err :classpath/resolver-exit {:exit (:exit outcome)})

      :else
      (r/ok (str (:stdout outcome))))))

(defn resolve-with
  "Resolve closed classpath Evidence for `session` under adapter `config`.
   Returns `(r/ok Evidence)`, which may carry a :shortfall status (for an
   unresolved project root or refused entries), or an error Result when the
   resolver itself was misconfigured or its subprocess failed."
  [config session]
  (let [{:keys [executable aliases runner canonicalize-fn scope-root-fn home]
         :or {runner process-runner
              canonicalize-fn real-path}} config
        limits {:timeout-ms (or (:timeout-ms config) default-timeout-ms)
                :output-limit-bytes (or (:output-limit-bytes config)
                                        default-output-limit-bytes)}
        aliases (vec aliases)
        project-root (some-> (try (session-project-root session scope-root-fn)
                                  (catch Throwable _ nil))
                             real-path)
        trust (trust-for session config)]
    (if-not project-root
      (r/ok (cp/resolve-evidence {:project-root nil :aliases aliases
                                  :raw-entries [] :trust trust}))
      (let [command (cp/spath-command {:executable executable
                                       :aliases aliases
                                       :project-root project-root
                                       :home home})]
        (if-let [why (:error command)]
          (r/err :classpath/resolver-misconfigured {:reason why})
          (let [spath (run-spath runner (:ok command) limits)]
            (if (r/err? spath)
              spath
              (r/ok (cp/resolve-evidence
                     {:project-root project-root
                      :aliases aliases
                      :raw-entries (cp/parse-classpath (:ok spath))
                      :trust trust
                      :canonicalize-fn canonicalize-fn})))))))))

(defrecord ToolsDepsResolver [config]
  cp/ITargetClasspathResolver
  (resolve-classpath [_ session _opts]
    (resolve-with config session)))

(defn tools-deps-resolver
  "Construct the tools.deps `ITargetClasspathResolver`. `config` keys:
   :executable (absolute; default `default-executable`), :home (default the
   JVM's user.home), :aliases [simple keywords], :scope-root-fn,
   :workspace-local-roots, :target-source-roots, :timeout-ms,
   :output-limit-bytes, :runner (process port, default `process-runner`) and
   :canonicalize-fn (default `real-path`)."
  ([] (tools-deps-resolver {}))
  ([config]
   (->ToolsDepsResolver
    (merge {:executable (default-executable)
            :home (System/getProperty "user.home")
            :aliases []}
           config))))
