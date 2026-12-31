;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.test-ops
  "MCP handler for the carto `run-tests` verb: hot in-process test runner.

   Injects a project's test/dev paths onto the live classloader, reloads the
   changed source namespaces the target sits on, (re)loads the test namespace,
   runs clojure.test with the report captured, and returns a structured summary.

   A hot runner reloads the test namespace but the image keeps whatever copy of
   the SOURCE namespaces it already had, so a run can otherwise report green for
   code no longer on disk. The freshness pass reloads the changed ones, and
   names in :loader-stale the ones it refuses to reload (a defprotocol/defrecord
   reload orphans live instances) — a run carrying :loader-stale reports
   :passed? false whatever the assertion tally says.

   Public surface:
     - inject-test-paths! : idempotently addURL :test/:dev :extra-paths dirs
     - inject-test-deps!  : idempotently add :test/:dev :extra-deps libs
     - handle-run-tests   : the carto command handler"
  (:require [clojure.string :as str]
            [clojure.java.io :as io]
            [clojure.edn :as edn]
            [clojure.test :as test]
            [hive-carto.cartography.config :as config]
            [hive-carto.cartography.handlers.common
             :refer [text-result error-result coerce-bool]]
            [hive-carto.cartography.worker-jvm :as worker-jvm]))

;; =============================================================================
;; Serving-JVM guard
;; =============================================================================

(defn serving-jvm?
  "True when THIS JVM is the host's shared JVM. See `worker-jvm/serving-jvm?`,
   the one definition; kept here as the seam this handler's tests redefine."
  []
  (worker-jvm/serving-jvm?))

(def ^:private serving-jvm-refusal
  "Why a hot test run inside the serving JVM is refused, and what to do instead."
  (str "run-tests: REFUSED — this is the JVM serving hive-mcp.\n\n"
       "A test namespace's fixtures are real functions against real global "
       "state. Run here, they reset the very registries the server is using: "
       "`multi.registry/reset-for-test!` and `extensions.registry/clear-all!` "
       "have emptied the live tool registry mid-session, and only a full boot "
       "restores it. Reload churn from the injected paths also reports "
       "failures that do not reproduce in a clean JVM.\n\n"
       "Run the suite in a JVM you started, from the project directory:\n"
       "  clojure -M:test-unit -n <the.test.ns>      # hive-mcp\n"
       "  clojure -M:test -n <the.test.ns>           # most hive libs\n"
       "Do NOT use -M:dev in hive-mcp: dev/user.clj boots a second system "
       "against the same stores.\n\n"
       "If you have weighed that and still want the hot path, pass "
       ":allow-serving-jvm true."))

;; =============================================================================
;; Classloader injection
;; =============================================================================

(defonce ^{:doc "Set of absolute path strings already addURL'd, for idempotency."}
  added-urls (atom #{}))

(defn- stable-loader
  "The topmost clojure.lang.DynamicClassLoader on the current chain — an ancestor
   of every per-thread baseLoader child. addURL here is visible to all threads.
   Falls back to the current baseLoader if no DynamicClassLoader is found."
  ^ClassLoader []
  (let [base (clojure.lang.RT/baseLoader)]
    (loop [cl base, best nil]
      (cond
        (nil? cl)                                    (or best base)
        (instance? clojure.lang.DynamicClassLoader cl) (recur (.getParent cl) cl)
        :else                                        (recur (.getParent cl) best)))))

(defn- dir->url
  ^java.net.URL [^java.io.File dir]
  (.toURL (.toURI dir)))

(defn- read-extra-paths
  "Absolute existing dirs from deps.edn :aliases {:test :dev} :extra-paths,
   resolved against project-dir. Missing/unparseable deps.edn -> #{}."
  [project-dir]
  (let [deps-file (io/file project-dir "deps.edn")]
    (if (.exists deps-file)
      (let [deps    (try (edn/read-string (slurp deps-file)) (catch Exception _ nil))
            aliases (:aliases deps)
            paths   (mapcat (fn [k] (get-in aliases [k :extra-paths])) [:test :dev])]
        (into #{}
              (comp (map #(io/file project-dir %))
                    (filter #(.isDirectory ^java.io.File %))
                    (map #(.getAbsolutePath ^java.io.File %)))
              paths))
      #{})))

(defn- read-extra-deps
  "Merged :test/:dev alias :extra-deps map from project-dir's deps.edn.
   Missing/unparseable deps.edn -> {}."
  [project-dir]
  (let [deps-file (io/file project-dir "deps.edn")]
    (if (.exists deps-file)
      (let [deps    (try (edn/read-string (slurp deps-file)) (catch Exception _ nil))
            aliases (:aliases deps)]
        (apply merge {} (map (fn [k] (get-in aliases [k :extra-deps] {})) [:test :dev])))
      {})))

(defn- absolutize-local-root
  "Resolve a relative :local/root coordinate against project-dir."
  [project-dir coord]
  (if-let [root (:local/root coord)]
    (let [f (io/file root)]
      (if (.isAbsolute f)
        coord
        (assoc coord :local/root (.getAbsolutePath (io/file project-dir root)))))
    coord))

(defn- runtime-libs
  "Lib symbols on the current runtime basis (startup deps + add-libs additions),
   or #{} when the basis is unavailable."
  []
  (or (try (set (keys (:libs ((requiring-resolve 'clojure.java.basis/current-basis)))))
           (catch Throwable _ nil))
      #{}))

(def ^:private added-libs
  "Lib symbols already injected via inject-test-deps! (idempotency guard)."
  (atom #{}))

(defn- source-roots
  "Absolute classpath source roots for a project: :test/:dev :extra-paths dirs
   plus hive-knowledge's test/ dir (special-cased)."
  [project-dir]
  (cond-> (read-extra-paths project-dir)
    (str/includes? (str project-dir) "hive-knowledge")
    (as-> c (let [t (io/file project-dir "test")]
              (if (.isDirectory t) (conj c (.getAbsolutePath t)) c)))))

(defn inject-test-paths!
  "Idempotently addURL each :test/:dev :extra-paths dir from project-dir's
   deps.edn onto the stable (shared) classloader. hive-knowledge is special-cased
   to always include its test/ dir. Guarded by `added-urls` so a repeat adds each
   path at most once.

   Returns {:injected [...] :already [...] :loader <str>}, plus :skipped with a
   reason when the chain carries no DynamicClassLoader — a plain `clojure -M`
   or test-runner JVM has an AppClassLoader baseLoader, which cannot take a
   URL. Injection is impossible there, not erroneous."
  [project-dir]
  (let [loader (stable-loader)]
    (cond
      (nil? project-dir)
      {:injected [] :already [] :loader nil}

      (not (instance? clojure.lang.DynamicClassLoader loader))
      {:injected [] :already [] :loader (.getSimpleName (class loader))
       :skipped  (str "no DynamicClassLoader on the chain (baseLoader is "
                      (.getSimpleName (class loader))
                      ") — test paths cannot be injected into this JVM")}

      :else
      (let [candidates (source-roots project-dir)]
        (reduce
         (fn [acc dir]
           (if (contains? @added-urls dir)
             (update acc :already conj dir)
             (do (.addURL ^clojure.lang.DynamicClassLoader loader (dir->url (io/file dir)))
                 (swap! added-urls conj dir)
                 (update acc :injected conj dir))))
         {:injected [] :already [] :loader (.getSimpleName (class loader))}
         (sort candidates))))))

(defn inject-test-deps!
  "Idempotently resolve+add each :test/:dev :extra-deps lib from project-dir's
   deps.edn that is absent from the runtime basis (clojure.repl.deps/add-libs,
   per-lib fallback when the batch resolve fails). Never throws. Returns
   {:added [...] :present [...] :failed {lib err-str}}."
  [project-dir]
  (if (nil? project-dir)
    {:added [] :present [] :failed {}}
    (let [wanted  (reduce-kv
                   (fn [m lib coord] (assoc m lib (absolutize-local-root project-dir coord)))
                   {}
                   (read-extra-deps project-dir))
          have    (into (runtime-libs) @added-libs)
          libmap  (reduce-kv (fn [m lib coord] (if (contains? have lib) m (assoc m lib coord)))
                             {}
                             wanted)
          present (vec (filter #(contains? have %) (keys wanted)))
          add!    (fn [m] (binding [*repl* true]
                            ((requiring-resolve 'clojure.repl.deps/add-libs) m)))]
      (if (empty? libmap)
        {:added [] :present present :failed {}}
        (let [{:keys [added failed]}
              (try
                (add! libmap)
                {:added (vec (keys libmap)) :failed {}}
                (catch Throwable _
                  (reduce-kv
                   (fn [acc lib coord]
                     (try
                       (add! {lib coord})
                       (update acc :added conj lib)
                       (catch Throwable e
                         (assoc-in acc [:failed lib] (str e)))))
                   {:added [] :failed {}}
                   libmap)))]
          (swap! added-libs into added)
          {:added (vec added) :present present :failed failed})))))

;; =============================================================================
;; Test execution
;; =============================================================================

(def ^:private report-value-max-chars
  "Longest printed form a failure's :expected/:actual/:message may carry."
  2000)

(defn- report-safe-value
  "A failure value as a bounded, printable string, safe for any JSON writer.
   nil and strings within bound pass through as themselves. Printing is bounded
   by *print-length*/*print-level* (an infinite lazy seq or a deep structure
   terminates), the text is cut at `report-value-max-chars`, and a value whose
   printer throws becomes a placeholder naming its class."
  [v]
  (if (nil? v)
    nil
    (let [s (if (string? v)
              v
              (try
                (binding [*print-length*         32
                          *print-level*          8
                          *print-meta*           false
                          *print-namespace-maps* false
                          *print-dup*            false]
                  (pr-str v))
                (catch Throwable e
                  (str "#<unprintable " (.getName (class v)) ": "
                       (.getName (class e)) ">"))))
          n (count s)]
      (if (> n report-value-max-chars)
        (str (subs s 0 report-value-max-chars)
             "...<truncated " (- n report-value-max-chars) " chars>")
        s))))

(defn- report-safe-failure
  "The :fail/:error detail kept in :failures, reduced to JSON-safe values:
   :file and :line as reported, :expected/:actual/:message as bounded strings
   (see `report-safe-value`). Never holds the raw value a test compared."
  [m]
  (let [line (:line m)]
    {:file     (some-> (:file m) str)
     :line     (when (integer? line) line)
     :expected (report-safe-value (:expected m))
     :actual   (report-safe-value (:actual m))
     :message  (report-safe-value (:message m))}))

(defn- counting-report
  "A clojure.test/report replacement that tallies :pass/:fail/:error into
   `counters` and collects fail/error detail into `failures`, independent of the
   global report multimethod — immune to any stray (defmethod report ...) that
   would otherwise swallow failures and produce a false green. The detail is
   stored report-safe (`report-safe-failure`), never as the raw values."
  [counters failures]
  (fn [m]
    (case (:type m)
      :pass           (swap! counters update :pass inc)
      :fail           (do (swap! counters update :fail inc)
                          (swap! failures conj (report-safe-failure m)))
      :error          (do (swap! counters update :error inc)
                          (swap! failures conj (report-safe-failure m)))
      :begin-test-var (swap! counters update :test inc)
      nil)))

(defn- run-one
  "Require ns-sym (:reload) and run its clojure.test tests under an independent
   counting report (immune to global report contamination). Returns
   {:namespace :summary :passed? :failures :report} or {:namespace :error}.
   :failures holds report-safe strings, so :report prints them as they are."
  [ns-sym]
  (try
    (require ns-sym :reload)
    (let [sw       (java.io.StringWriter.)
          counters (atom {:test 0 :pass 0 :fail 0 :error 0})
          failures (atom [])]
      (binding [test/*test-out* sw]
        (with-redefs [test/report (counting-report counters failures)]
          (test/run-tests ns-sym)))
      (let [summary @counters
            fails   @failures
            shown   (fn [s] (if (nil? s) "nil" s))]
        {:namespace (str ns-sym)
         :summary   summary
         :passed?   (and (zero? (:fail summary 0)) (zero? (:error summary 0)))
         :failures  fails
         :report    (if (seq fails)
                      (str/join "\n"
                        (map (fn [f] (str "FAIL " (:file f) ":" (:line f)
                                          " — expected " (shown (:expected f))
                                          ", actual " (shown (:actual f))))
                             fails))
                      (str/trim (str sw)))}))
    (catch Throwable e
      {:namespace (str ns-sym)
       :error     (str (.getName (class e)) ": " (.getMessage e))})))

(defn- path->ns
  "Namespace symbol from a test file, relative to its classpath source root."
  [root-dir ^java.io.File f]
  (let [rel (-> (.toPath (io/file root-dir))
                (.relativize (.toPath f))
                str)]
    (-> rel
        (str/replace #"\.cljc?$" "")
        (str/replace \_ \-)
        (str/replace \/ \.)
        symbol)))

(defn- file->ns
  "Derive a ns symbol for file f using the longest source-root that contains it."
  [roots ^java.io.File f]
  (let [fp   (.getAbsolutePath f)
        root (->> roots
                  (filter #(str/starts-with? fp (str % "/")))
                  (sort-by count)
                  last)]
    (when root (path->ns root f))))

(defn- test-nses-in-dir
  "All *-test namespace symbols under scan-dir, named relative to source roots."
  [scan-dir roots]
  (->> (file-seq (io/file scan-dir))
       (filter #(and (.isFile ^java.io.File %)
                     (re-find #"_test\.cljc?$" (.getName ^java.io.File %))))
       (keep #(file->ns roots %))
       sort))

(defn- merge-summaries
  [summaries]
  (apply merge-with + {:test 0 :pass 0 :fail 0 :error 0}
         (map #(select-keys % [:test :pass :fail :error]) summaries)))

(defonce ^{:private true
           :doc "Absolute source path -> the mtime this JVM last (re)loaded it at.
   Advanced ONLY after a namespace has actually been loaded from that file; a
   refused or failed reload deliberately leaves the baseline behind, so the
   staleness it stands for keeps being reported for the life of this JVM."}
  source-mtimes (atom {}))

(def ^:private jvm-start-ms
  "Epoch-ms this JVM started, or nil when the runtime bean is unavailable.
   The load-time baseline for a namespace this JVM has never stat'd: a file older
   than JVM start cannot have changed since the image loaded it. nil means the
   baseline is UNKNOWN, which `source-stale?` reads as stale, never as fresh."
  (delay (try (.getStartTime (java.lang.management.ManagementFactory/getRuntimeMXBean))
              (catch Throwable _ nil))))

(defn- ns->source-file
  "The .clj/.cljc File a namespace loads from, but only when it resolves under a
   DIRECTORY classpath root. nil for jar-borne or absent namespaces: a jar entry
   cannot change under a running JVM, so it is never a reload candidate."
  ^java.io.File [ns-sym]
  (let [base (-> (name ns-sym) (str/replace "-" "_") (str/replace "." "/"))]
    (some (fn [ext]
            (try
              (when-let [u (io/resource (str base ext))]
                (when (= "file" (.getProtocol ^java.net.URL u))
                  (let [f (io/as-file u)]
                    (when (and f (.isFile ^java.io.File f)) f))))
              (catch Throwable _ nil)))
          [".clj" ".cljc"])))

(defn- libspec-nses
  "Namespace symbols named by ONE :require/:use clause, prefix lists expanded.
   `[a.b :as b]` -> (a.b); `(a.b c [d :as d])` -> (a.b.c a.b.d)."
  [clause]
  (cond
    (symbol? clause) [clause]

    (sequential? clause)
    (let [[head & tail] clause]
      (when (symbol? head)
        (if (and (seq tail) (not (keyword? (first tail))))
          (mapcat (fn [sub] (map #(symbol (str head "." %)) (libspec-nses sub))) tail)
          [head])))

    :else nil))

(defn- ns-decl-deps
  "Namespace symbols the file's `ns` form requires/uses, prefix lists expanded.

   THROWS when no ns form can be read. A file whose declaration is unreadable has
   an UNKNOWN dependency subtree, and answering that with an empty seq would forge
   evidence of freshness for every namespace under it."
  [^java.io.File f]
  (with-open [r (java.io.PushbackReader. (io/reader f))]
    (binding [*read-eval* false]
      (let [opts {:read-cond :allow :features #{:clj :default} :eof ::eof}
            decl (loop [n 0]
                   (let [form (read opts r)]
                     (cond
                       (= ::eof form)                        nil
                       (and (seq? form) (= 'ns (first form))) form
                       (>= n 8)                              nil
                       :else                                 (recur (inc n)))))]
        (when (nil? decl)
          (throw (ex-info "no readable ns form" {:file (.getAbsolutePath f)})))
        (into []
              (comp (filter seq?)
                    (filter #(#{:require :use} (first %)))
                    (mapcat rest)
                    (mapcat libspec-nses)
                    (filter symbol?))
              (rest decl))))))

(defn- source-dep-plan
  "Dependencies-first walk of ns-sym's transitive SOURCE deps.

   Returns {:order [ns ...] :files {ns File} :deps {ns [ns ...]} :unreadable #{ns}}.
   `order` is post-order (a dependency precedes its dependents), excludes ns-sym
   itself, and holds only namespaces backed by an on-disk file. `deps` keeps the
   declared edges so a reload can be propagated to dependents. `unreadable` names
   namespaces whose ns form would not read: their subtree was never walked, so
   they are reported rather than assumed clean."
  [ns-sym]
  (let [state (atom {:order [] :files {} :deps {} :unreadable #{} :seen #{}})]
    (letfn [(walk [n]
              (when-not (contains? (:seen @state) n)
                (swap! state update :seen conj n)
                (when-let [f (ns->source-file n)]
                  (swap! state assoc-in [:files n] f)
                  (let [deps (try (ns-decl-deps f) (catch Throwable _ ::unreadable))]
                    (if (= ::unreadable deps)
                      (swap! state update :unreadable conj n)
                      (do (swap! state assoc-in [:deps n] (vec deps))
                          (run! walk deps))))
                  (swap! state update :order conj n))))]
      (walk ns-sym))
    (let [{:keys [order files deps unreadable]} @state]
      {:order      (vec (remove #(= % ns-sym) order))
       :files      files
       :deps       deps
       :unreadable unreadable})))

(defn- orphaning-reload?
  "True when reloading LOADED namespace n would orphan live instances: n owns a
   generated class (defrecord/deftype/definterface land in its ns-imports under
   its own munged package) or interns a protocol (a map carrying :on-interface).
   Reloading either rebinds the protocol var / redefines the class, and every
   instance already built against the old one stops satisfying it — the hazard
   `parser-pool.lifecycle/live?` exists to detect after the fact.

   An UNLOADED namespace answers false: nothing live can be orphaned. Any failure
   to decide answers TRUE — an undecidable case must not be reloaded."
  [n]
  (try
    (if-let [nsobj (find-ns n)]
      (let [pkg (str (munge (name n)) ".")]
        (boolean
         (or (some (fn [[_ c]]
                     (and (class? c) (str/starts-with? (.getName ^Class c) pkg)))
                   (ns-imports nsobj))
             (some (fn [v]
                     (let [x (try (deref v) (catch Throwable _ nil))]
                       (and (map? x) (contains? x :on-interface))))
                   (vals (ns-interns nsobj))))))
      false)
    (catch Throwable _ true)))

(defn- source-stale?
  "True when this image carries namespace n from a copy of f older than what is on
   disk now.

   An UNLOADED namespace is never stale: requiring the test namespace loads it
   fresh from disk. For a loaded one the baseline is the mtime this JVM last
   loaded that file at, falling back to JVM start time. With no baseline at all,
   or an unreadable mtime, the answer is TRUE: not knowing when the image was
   loaded is not evidence that the image is current."
  [n ^java.io.File f]
  (if (nil? (find-ns n))
    false
    (let [mt   (.lastModified f)
          base (or (get @source-mtimes (.getAbsolutePath f)) @jvm-start-ms)]
      (cond
        (zero? mt)  true
        (nil? base) true
        :else       (> mt base)))))

(defn- macro-bearing?
  "True when LOADED namespace n interns a macro.

   A macro is expanded into its callers at compile time, so reloading n leaves
   every namespace that used one of its macros carrying the OLD expansion. Those
   dependents must be reloaded too — or reported — which is why a successful
   reload of a macro-bearing namespace propagates down its dependents.
   Undecidable answers TRUE: propagating one reload too many is recoverable,
   claiming a dependent is current when it is not is the bug being fixed."
  [n]
  (try
    (boolean (when-let [nsobj (find-ns n)]
               (some #(:macro (meta %)) (vals (ns-interns nsobj)))))
    (catch Throwable _ true)))

(defn- reload-ns!
  "Reload exactly namespace n (never :reload-all: dependents are decided one at a
   time by `refresh-source-deps!`, which knows which of them can survive it).
   Returns nil; throws whatever the load throws."
  [n]
  (require n :reload)
  nil)

(def ^:private loader-stale-hint
  "What a non-empty :loader-stale means and how to get a trustworthy answer."
  (str "loader-stale: these source namespaces CHANGED on disk and were NOT "
       "reloaded, so this run executed partly against code that is no longer "
       "what you edited. Each one either defines a defprotocol/defrecord/deftype "
       "— reloading it orphans every live instance already built against the old "
       "protocol var or class — or its freshness could not be established at all. "
       "A passing assertion tally under a non-empty :loader-stale is NOT a clean "
       "green (:passed? is false for exactly that reason). Re-run in a FRESH "
       "JVM before believing the result:\n"
       "  clojure -M:test -n <the.test.ns>"))

(defn- refresh-source-deps!
  "Reload, dependencies first, every CHANGED source namespace ns-sym transitively
   requires, so a hot run cannot report on source that has since changed.

   A namespace is refreshed when its file postdates the copy this image loaded,
   or when a macro-bearing dependency was just reloaded under it (its inlined
   expansions are the old ones). It is reloaded ONLY when reloading it cannot
   orphan live instances.

   Returns {:reloaded [str] :loader-stale [str] :reload-errors {str str}}.
   Everything not reloaded but needing it — protocol/record bearers, unreadable
   ns forms, reloads that threw, and any namespace whose freshness could not be
   decided — is named in :loader-stale, and its mtime baseline is deliberately
   NOT advanced, so it keeps reporting stale for the life of this JVM.

   A reload that THREW does not propagate to dependents: the image still holds
   the old copy, which is exactly what those dependents were compiled against."
  [ns-sym]
  (try
    (let [{:keys [order files deps unreadable]} (source-dep-plan ns-sym)
          res (reduce
               (fn [acc n]
                 (let [^java.io.File f (get files n)
                       p     (.getAbsolutePath f)
                       mt    (.lastModified f)
                       must? (or (contains? unreadable n)
                                 (source-stale? n f)
                                 (boolean (some (:macro-dirty acc) (get deps n))))]
                   (cond
                     (not must?)
                     (do (swap! source-mtimes assoc p mt) acc)

                     (contains? unreadable n)
                     (update acc :loader-stale conj (str n))

                     (orphaning-reload? n)
                     (update acc :loader-stale conj (str n))

                     :else
                     (let [macros? (macro-bearing? n)]
                       (try
                         (reload-ns! n)
                         (swap! source-mtimes assoc p mt)
                         (cond-> (update acc :reloaded conj (str n))
                           macros? (update :macro-dirty conj n))
                         (catch Throwable e
                           (-> acc
                               (update :loader-stale conj (str n))
                               (assoc-in [:reload-errors (str n)]
                                         (str (.getName (class e)) ": " (.getMessage e))))))))))
               {:reloaded [] :loader-stale [] :reload-errors {} :macro-dirty #{}}
               order)]
      (-> res
          (dissoc :macro-dirty)
          (update :loader-stale
                  (fn [stale] (vec (distinct (into stale (map str) unreadable)))))))
    (catch Throwable e
      {:reloaded      []
       :loader-stale  [(str ns-sym)]
       :reload-errors {(str ns-sym)
                       (str "source-dep freshness check failed: "
                            (.getName (class e)) ": " (.getMessage e))}})))

(defn- run-one-fresh
  "run-one, preceded by a dependencies-first reload of the changed source
   namespaces the test namespace sits on (see refresh-source-deps!).

   Adds to run-one's map:
     :reloaded      [str]     source namespaces reloaded before the run
     :reload-errors {str str} present only when a reload threw
     :loader-stale  [str]     changed source namespaces this runner REFUSED to
                              reload, or could not classify
     :hint          str       the fresh-JVM remedy, present iff :loader-stale is
     :tests-passed? bool      the raw assertion verdict, preserved

   When :loader-stale is non-empty the run saw stale code, so :passed? is FALSE
   even if every assertion passed: a caller gating on :passed? must never read a
   possibly-stale run as a clean green."
  [ns-sym]
  (let [{:keys [reloaded loader-stale reload-errors]} (refresh-source-deps! ns-sym)
        res (run-one ns-sym)
        res (cond-> res
              (seq reloaded)      (assoc :reloaded reloaded)
              (seq reload-errors) (assoc :reload-errors reload-errors))]
    (if (seq loader-stale)
      (assoc res
             :loader-stale  (vec loader-stale)
             :hint          loader-stale-hint
             :tests-passed? (true? (:passed? res))
             :passed?       false)
      res)))

;; =============================================================================
;; Worker-JVM path — where run-tests goes when called in the serving JVM
;; =============================================================================

(def ^:private worker-report-max-chars
  "Tail of the clojure.test report carried back from a worker."
  20000)

(defn worker-test-form
  "The form a worker evaluates to run `nses`: each reloaded with its
   dependencies (a warm worker must never test an old copy of the source),
   run under a captured report, summarized as data."
  [nses]
  (list 'do
        '(require 'clojure.test)
        (list 'let ['out '(java.io.StringWriter.)]
              (list 'binding ['clojure.test/*test-out* 'out]
                    (list 'let ['results
                                (list 'mapv
                                      '(fn [n]
                                         (try
                                           (require n :reload-all)
                                           {:namespace (str n)
                                            :summary   (select-keys (clojure.test/run-tests n)
                                                                    [:test :pass :fail :error])}
                                           (catch Throwable t
                                             {:namespace (str n)
                                              :error     (str (.getName (class t)) ": "
                                                              (.getMessage t))})))
                                      (list 'quote (vec nses)))]
                          '{:results results :report (str out)})))))

(defn- run-tests-in-worker
  "Run `nses` in a worker JVM for `project-dir` and shape the answer like the
   in-process runner's."
  [{:keys [project-dir scope nses ns-name dir-path timeout-ms]}]
  (let [{:keys [aliases sdeps]} (worker-jvm/project-spec project-dir)]
    (try
      (let [{:keys [value error out]}
            (worker-jvm/eval-in! project-dir (worker-test-form nses)
                                 {:aliases aliases :sdeps sdeps :timeout-ms timeout-ms})]
        (if error
          (error-result (str "run-tests: the worker JVM failed evaluating the run: " error))
          (let [{:keys [results report]} value
                errored (filter :error results)
                summary (merge-summaries (keep :summary results))
                passed? (and (zero? (:fail summary 0))
                             (zero? (:error summary 0))
                             (empty? errored)
                             (seq results))
                tail    (fn [s] (when s (subs s (max 0 (- (count s) worker-report-max-chars)))))]
            (text-result
             (cond-> {:command "run-tests"
                      :scope   scope
                      :ran-in  "worker-jvm"
                      :aliases (mapv name aliases)
                      :summary summary
                      :passed? (boolean passed?)
                      :errors  (mapv #(select-keys % [:namespace :error]) errored)
                      :report  (tail report)}
               ns-name     (assoc :namespace ns-name)
               dir-path    (assoc :dir dir-path :count (count nses) :results results)
               (seq out)   (assoc :worker-output (tail out)))))))
      (catch clojure.lang.ExceptionInfo e
        (error-result (str "run-tests: " (ex-message e)
                           (when (= :carto/worker-start-failed (:tag (ex-data e)))
                             (str "\n\n" serving-jvm-refusal))))))))

;; =============================================================================
;; Handler
;; =============================================================================

(defn handle-run-tests
  "Hot in-process test runner. Injects the project's test deps + test paths,
   refreshes the changed source namespaces under the target, runs clojure.test,
   and returns a captured summary.

   Params:
     :namespace (str) — a single test ns to require+run (takes precedence)
     :dir       (str) — abs or project-relative test root; runs all *-test nses
     :directory (str) — project directory / scope anchor (not a test root)
     :scope     (str) — project-id / abs path for path resolution (default: pwd)
     :preview?  (bool)— inject paths + list targets without running
     :allow-serving-jvm (bool) — opt out of the serving-JVM refusal

   NEVER runs fixtures inside the JVM serving hive-mcp (see `serving-jvm?`):
   test fixtures reset the registries that JVM is serving from. There the run
   goes to a pooled worker JVM (`worker-jvm`, sandboxed user.home, killed past
   :worker-timeout-ms, default 600000) and the answer carries
   :ran-in \"worker-jvm\". `:preview?` is exempt: it injects paths and lists
   targets without running a fixture.

   Scope resolution order is explicit :scope, then explicit :directory, then
   the namespace-derived project, then pwd. `:dir` alone selects a bounded
   directory test run; transport-level `:directory` must never expand that run.

   Paths and deps are injected BEFORE the run, never after it: the freshness
   walk resolves source files off the classpath, and a walk performed before
   injection would find nothing and report a stale image as clean.

   Returns text-result:
     namespace mode -> {:namespace :summary {:test :pass :fail :error} :passed? :report :injected :deps-injected}
     dir mode       -> {:dir :summary (merged) :passed? :results [...] :injected :deps-injected}

   Either mode also carries :loader-stale [ns ...], :hint and :tests-passed?
   when a changed source dependency was left unreloaded (see `run-one-fresh`).
   :passed? is FALSE whenever :loader-stale is non-empty, so a run that saw
   stale code can never be read as a clean green."
  [{:keys [namespace dir directory scope preview? allow-serving-jvm] :as _params}]
  (let [scope-str     (when (string? scope) (not-empty (str/trim scope)))
        directory-str (when (string? directory) (not-empty (str/trim directory)))
        preview?      (coerce-bool preview?)
        allow-here?   (coerce-bool allow-serving-jvm)
        ns-name       (when (and (string? namespace) (not (str/blank? namespace)))
                        (str/trim namespace))
        ;; `:directory` is the standard Carto project-root anchor. Only `:dir`
        ;; may select test files, otherwise transport-provided :directory can
        ;; accidentally walk an entire project (and load unrelated broken tests).
        dir-arg       (when (and (string? dir) (not (str/blank? dir)))
                        (str/trim dir))
        derived       (when ns-name (first (str/split ns-name #"\.")))
        scope'        (config/resolve-scope-or-pwd (or scope-str directory-str derived))
        project-dir (config/scope->project-dir scope')
        dir-path    (when dir-arg
                      (let [d (io/file dir-arg)]
                        (.getAbsolutePath (if (.isAbsolute d) d (io/file project-dir dir-arg)))))
        roots       (source-roots project-dir)
        ;; DELAYED, not eager: the serving-JVM refusal below must land BEFORE
        ;; anything mutates this JVM's classloader. A guard placed under its
        ;; side effect is decoration.
        deps-inj    (delay (inject-test-deps! project-dir))
        injected    (delay (inject-test-paths! project-dir))]
    (cond
      (and (nil? ns-name) (nil? dir-path))
      (error-result
       "run-tests: provide :namespace (single test ns) or :dir (test root). :scope or :directory sets the project.")

      ;; In the serving JVM the run goes to a worker JVM (`worker-jvm`): the
      ;; fixtures that reset registries and resolve default store paths run
      ;; there, against a sandboxed user.home, and a runaway run is killed.
      (and (serving-jvm?) (not preview?) (not allow-here?))
      (run-tests-in-worker {:project-dir project-dir
                            :scope       scope'
                            :ns-name     ns-name
                            :dir-path    dir-path
                            :nses        (if ns-name
                                           [(symbol ns-name)]
                                           (vec (test-nses-in-dir dir-path roots)))
                            :timeout-ms  (or (some-> (:worker-timeout-ms _params) long)
                                             600000)})

      preview?
      (text-result
       (cond-> {:command "run-tests" :scope scope' :project-dir project-dir
                :injected @injected :deps-injected @deps-inj :preview true}
         ns-name  (assoc :would-run-namespace ns-name)
         dir-path (assoc :would-run-dir dir-path
                         :discovered (mapv str (test-nses-in-dir dir-path roots)))))

      ns-name
      (let [inj  @injected
            deps @deps-inj
            res  (run-one-fresh (symbol ns-name))]
        (text-result (assoc res :command "run-tests" :scope scope'
                            :injected inj :deps-injected deps)))

      :else
      (let [inj     @injected
            deps    @deps-inj
            nses    (test-nses-in-dir dir-path roots)
            results (mapv run-one-fresh nses)
            errored (filter :error results)
            summary (merge-summaries (keep :summary results))
            stale   (vec (distinct (mapcat :loader-stale results)))
            green?  (and (zero? (:fail summary 0))
                         (zero? (:error summary 0))
                         (empty? errored))]
        (text-result
         (cond-> {:command  "run-tests"
                  :scope    scope'
                  :dir      dir-path
                  :count    (count nses)
                  :summary  summary
                  :passed?  (and green? (empty? stale))
                  :errors   (mapv #(select-keys % [:namespace :error]) errored)
                  :results  results
                  :injected inj
                  :deps-injected deps}
           (seq stale) (assoc :loader-stale  stale
                              :hint          loader-stale-hint
                              :tests-passed? green?)))))))
