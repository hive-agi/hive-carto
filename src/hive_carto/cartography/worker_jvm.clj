;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.worker-jvm
  "A small pool of worker JVMs for the carto work that must not run in the JVM
   serving hive-mcp: running a project's tests, and anything else that loads
   and executes the code under analysis.

   Why a separate JVM and not a thread:
     - Test fixtures and instrumented code mutate global state. In the serving
       JVM they have emptied live registries and, through default store paths,
       migrated a live Datalevin store.
     - CPU-bound work cannot be cancelled in-process. A worker that outlives
       its budget is KILLED, which is the only cancellation that always works.
     - Its heap and GC are its own, so one heavy run never pauses every agent.

   SHAPE
     - A worker is keyed by (project dir, aliases, deps overlay). Workers are
       reused while warm and reaped after `idle-ms`.
     - At most `max-workers` exist host-wide (HIVE_CARTO_WORKER_JVMS); a
       request that finds the pool full and nothing idle to evict waits up
       to `acquire-wait-ms`, then fails loud.
     - Each worker gets `-Duser.home=<sandbox dir>`, so every default store
       path and config file it could resolve is a scratch path, never a live
       one, and `-Xmx` from `worker-heap` (HIVE_CARTO_WORKER_HEAP).
     - Transport is Clojure's own socket prepl (clojure.core.server/io-prepl),
       enabled by a JVM system property: no dependency is added to the
       project's classpath.
     - One evaluation at a time per worker.

   `eval-in!` is the whole public surface most callers need."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-carto.carto-editing.bridges :as bridges]
            [hive-carto.runtime.ports :as ports]
            [hive-di.file :as di-file]
            [hive-dsl.result :as r]
            [hive-shape.fs.roots :as roots]
            [hive-spi.log.ports :as log])
  (:import [java.io BufferedReader PushbackReader Writer]
           [java.net ServerSocket Socket]
           [java.util.concurrent Semaphore TimeUnit]))

;; =============================================================================
;; Configuration
;; =============================================================================

(def max-workers
  "Worker JVMs alive at once, host-wide."
  (or (some-> (System/getenv "HIVE_CARTO_WORKER_JVMS") parse-long (max 1)) 2))

(def worker-heap
  "Max heap per worker JVM."
  (or (System/getenv "HIVE_CARTO_WORKER_HEAP") "1g"))

(def idle-ms
  "A worker unused this long is shut down."
  (* 10 60 1000))

(def start-timeout-ms
  "How long a worker may take to start (dependency resolution included)."
  (* 5 60 1000))

(def acquire-wait-ms
  "How long a request waits for a worker slot when the pool is full."
  60000)

(defn- sandbox-home
  "The user.home every worker JVM is given."
  []
  (let [d (io/file (System/getProperty "java.io.tmpdir") "hive-carto-worker-home")]
    (.mkdirs d)
    (.getAbsolutePath d)))

;; =============================================================================
;; Where work runs
;; =============================================================================

(defn serving-jvm?
  "True when THIS JVM is a host's shared JVM: the one whose registries, stores
   and heap every agent shares, and so the one that must never execute the
   code under analysis.

   Answered from the HOST PORTS the addon was initialized with, never by
   naming host namespaces: an addon that reaches into its host's internals is
   coupled to one host. A host declares it explicitly with the
   `:host/shared-jvm?` port. Absent that, a JVM whose host injected the
   :carto memory store is a host JVM, because only a host serving agents does
   that; a dev or test JVM with no host ports is not.

   False on every error: a guard that throws takes down what it protects."
  []
  (try
    (boolean
     (if (ports/available? :host/shared-jvm?)
       (ports/invoke! :host/shared-jvm?)
       (ports/available? :memory/store)))
    (catch Throwable _ false)))

(defn project-deps
  "The project's deps.edn map, or nil. Read through hive-shape's
   `fs.roots/read-deps-edn`, the shared deps.edn reader, never a private one."
  [project-dir]
  (let [deps (roots/read-deps-edn project-dir)]
    (when (map? deps) deps)))

(defn project-spec
  "How a worker for `project-dir` is built: the :test alias when the project
   declares one (test and generative deps live there), and the project's
   local.deps.edn overlay when it has one, the same overrides a developer's
   own test run uses. local.deps.edn is read with hive-di's `file/read-edn`.
   -> {:aliases [...] :sdeps map-or-nil}"
  [project-dir]
  (let [deps  (project-deps project-dir)
        local (r/rescue nil
                (let [res (di-file/read-edn (io/file project-dir "local.deps.edn"))]
                  (when (r/ok? res) (:ok res))))]
    {:aliases (if (get-in deps [:aliases :test]) [:test] [])
     :sdeps   (when (map? local) local)}))

(defn project-dir-of
  "The project directory holding `path`: the one walk-up carto already has
   (`carto-editing.bridges/project-dir-of`, nearest deps.edn or
   .hive-project.edn), never a second copy."
  [path]
  (when path
    (bridges/project-dir-of (str path))))

;; =============================================================================
;; Pool state
;; =============================================================================

(defonce ^:private slots (Semaphore. (int max-workers) true))

(defonce ^:private workers
  ;; key -> {:process :socket :reader :writer :lock :last-used :key}
  (atom {}))

(defn- free-port []
  (with-open [s (ServerSocket. 0)] (.getLocalPort s)))

(defn worker-key
  "Pool key for a worker over `project-dir` with `aliases` and `sdeps`."
  [project-dir aliases sdeps]
  [(.getCanonicalPath (io/file project-dir)) (vec aliases) sdeps])

(defn- launch-command
  "The `clojure` command line for a worker. `sdeps` is an EDN deps map (or
   nil) layered on the project's deps; a :carto-worker alias blanking
   :main-opts is added to it so a project alias's test runner never starts."
  [{:keys [aliases sdeps port]}]
  (let [overlay (assoc-in (or sdeps {}) [:aliases :carto-worker] {:main-opts []})
        alias-arg (str "-M" (str/join (map #(str ":" (name %)) (concat aliases [:carto-worker]))))]
    ["clojure"
     "-Sdeps" (pr-str overlay)
     (str "-J-Duser.home=" (sandbox-home))
     (str "-J-Xmx" worker-heap)
     "-J-XX:+ExitOnOutOfMemoryError"
     (str "-J-Dclojure.server.carto-worker={:port " port
          " :accept clojure.core.server/io-prepl}")
     alias-arg
     "-e" "(do (println :carto-worker-ready) (flush) @(promise))"]))

(defn- await-ready!
  "Block until the worker prints its ready line, or throw."
  [^Process process]
  (let [rdr      (BufferedReader. (io/reader (.getInputStream process)))
        deadline (+ (System/currentTimeMillis) start-timeout-ms)
        ready    (promise)]
    (future
      (try
        (loop []
          (when-let [line (.readLine rdr)]
            (when (str/includes? line ":carto-worker-ready")
              (deliver ready true))
            (recur)))
        (catch Exception _ nil))
      (deliver ready false))
    (let [ok (deref ready (max 0 (- deadline (System/currentTimeMillis))) ::timeout)]
      (when-not (true? ok)
        (.destroyForcibly process)
        (throw (ex-info (str "carto worker JVM did not start"
                             (when (= ::timeout ok) (str " within " start-timeout-ms " ms")))
                        {:tag :carto/worker-start-failed}))))))

(defn- connect!
  [port]
  (let [deadline (+ (System/currentTimeMillis) 30000)]
    (loop []
      (let [s (try (Socket. "127.0.0.1" (int port)) (catch Exception _ nil))]
        (cond
          s s
          (> (System/currentTimeMillis) deadline)
          (throw (ex-info "carto worker prepl did not accept a connection"
                          {:tag :carto/worker-start-failed :port port}))
          :else (do (Thread/sleep 100) (recur)))))))

(defn- start-worker!
  [key {:keys [project-dir aliases sdeps]}]
  (let [port    (free-port)
        cmd     (launch-command {:aliases aliases :sdeps sdeps :port port})
        pb      (doto (ProcessBuilder. ^java.util.List cmd)
                  (.directory (io/file project-dir))
                  (.redirectErrorStream true))
        process (.start pb)]
    (log/info "carto worker JVM starting" {:project-dir project-dir :aliases aliases :port port})
    (await-ready! process)
    (let [socket (connect! port)]
      {:key       key
       :process   process
       :socket    socket
       :reader    (PushbackReader. (io/reader (.getInputStream socket)))
       :writer    (io/writer (.getOutputStream socket))
       :lock      (Object.)
       :busy      (atom false)
       :last-used (atom (System/currentTimeMillis))})))

(defn- stop-worker!
  "Kill a worker and give its slot back."
  [{:keys [^Process process ^Socket socket key] :as w}]
  (try (.close socket) (catch Exception _ nil))
  (when process (.destroyForcibly process))
  (let [[before _] (swap-vals! workers (fn [m] (if (identical? w (get m key)) (dissoc m key) m)))]
    ;; Only the call that actually removed the worker returns its slot.
    (when (identical? w (get before key))
      (.release slots)))
  nil)

(defn- evict-idle!
  "Stop workers idle past `idle-ms`, or (when `force-one?`) the least recently
   used worker that is not evaluating. Returns true when a slot was freed."
  [force-one?]
  (let [now   (System/currentTimeMillis)
        idle  (filter (fn [w] (and (not @(:busy w))
                                   (> (- now @(:last-used w)) idle-ms)))
                      (vals @workers))
        lru   (when (and force-one? (empty? idle))
                (some->> (vals @workers)
                         (remove (comp deref :busy))
                         (sort-by (comp deref :last-used))
                         first
                         vector))]
    (doseq [w (concat idle lru)] (stop-worker! w))
    (boolean (seq (concat idle lru)))))

(defn- acquire-worker!
  [key spec]
  (evict-idle! false)
  (or (get @workers key)
      (locking workers
        (or (get @workers key)
            (do
              (when-not (or (.tryAcquire slots)
                            (and (evict-idle! true) (.tryAcquire slots))
                            (.tryAcquire slots acquire-wait-ms TimeUnit/MILLISECONDS))
                (throw (ex-info (str "carto worker pool is full (" max-workers
                                     " JVMs busy). Retry later.")
                                {:tag :carto/worker-pool-full :max-workers max-workers})))
              (let [w (try (start-worker! key spec)
                           (catch Throwable t (.release slots) (throw t)))]
                (swap! workers assoc key w)
                w))))))

;; =============================================================================
;; Evaluation
;; =============================================================================

(defn- read-reply
  "Read prepl messages until the :ret for our form. Collects :out/:err text."
  [^PushbackReader reader]
  (let [out (StringBuilder.)]
    (loop []
      (let [msg (edn/read {:eof ::eof :default (fn [_ v] v)} reader)]
        (cond
          (= ::eof msg)
          (throw (ex-info "carto worker closed the connection" {:tag :carto/worker-died}))

          (#{:out :err} (:tag msg))
          (do (.append out (str (:val msg))) (recur))

          (= :ret (:tag msg))
          {:val (:val msg) :exception? (boolean (:exception msg)) :out (str out)}

          :else (recur))))))

(defn eval-in!
  "Evaluate `form` in a worker JVM for `project-dir` and return its value.

   opts:
     :aliases     deps aliases selecting the worker's classpath (e.g. [:test])
     :sdeps       EDN deps map layered on the project's deps (local overrides)
     :timeout-ms  wall-clock budget; past it the worker is KILLED (default 300000)

   -> {:value v :out str} where `v` is the form's value read back as EDN,
      or {:error msg :out str} when the form threw in the worker.

   Throws :carto/worker-timeout (after killing the worker),
   :carto/worker-pool-full, :carto/worker-start-failed or :carto/worker-died."
  [project-dir form {:keys [aliases sdeps timeout-ms] :or {timeout-ms 300000}}]
  (let [key (worker-key project-dir aliases sdeps)
        w   (acquire-worker! key {:project-dir project-dir :aliases aliases :sdeps sdeps})]
    (locking (:lock w)
      (reset! (:busy w) true)
      (reset! (:last-used w) (System/currentTimeMillis))
      (let [reply (future
                    (.write ^Writer (:writer w) (str (pr-str form) "\n"))
                    (.flush ^Writer (:writer w))
                    (read-reply (:reader w)))
            res   (try (deref reply timeout-ms ::timeout)
                       (catch java.util.concurrent.ExecutionException e
                         ;; The connection broke: this worker is unusable.
                         (stop-worker! w)
                         (throw (or (.getCause e) e)))
                       (catch InterruptedException e
                         ;; Our caller gave up while the worker is still
                         ;; evaluating. Its reply would be read by the NEXT
                         ;; caller as theirs, so the worker must go.
                         (future-cancel reply)
                         (stop-worker! w)
                         (throw e))
                       (finally (reset! (:busy w) false)))]
        (reset! (:last-used w) (System/currentTimeMillis))
        (cond
          (= ::timeout res)
          (do (future-cancel reply)
              (stop-worker! w)
              (throw (ex-info (str "carto worker evaluation exceeded " timeout-ms
                                   " ms; the worker JVM was killed")
                              {:tag :carto/worker-timeout :timeout-ms timeout-ms})))

          (:exception? res)
          {:error (str (:val res)) :out (:out res)}

          :else
          {:value (try (edn/read-string {:default (fn [_ v] v)} (:val res))
                       (catch Exception _ (:val res)))
           :out   (:out res)})))))

(defn status
  "Live workers: [{:project-dir :aliases :idle-ms :alive?}]."
  []
  (let [now (System/currentTimeMillis)]
    (mapv (fn [{:keys [key ^Process process last-used]}]
            {:project-dir (first key)
             :aliases     (second key)
             :idle-ms     (- now @last-used)
             :alive?      (.isAlive process)})
          (vals @workers))))

(defn shutdown!
  "Kill every worker JVM. Returns nil."
  []
  (run! stop-worker! (vals @workers))
  nil)
