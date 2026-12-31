;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.catchup-status
  "Carto health status for the catchup workflow.

   Gathers at-a-glance cartography readiness:
   - LSP sidecar up/down
   - Indexed form count (from :carto store via vectordb-facade)
   - Last scan timestamp (from cartography/handlers scan-state)

   Pure read-only — does NOT trigger scans or modify carto state.

   Moved here from hive-mcp.tools.catchup.carto on 2026-05-08 (DIP:
   hive-mcp must be carto-blind). hive-knowledge attaches `get-status`
   to hive-mcp's catchup pipeline via the `:catchup/carto-status`
   extension registered at addon-init time — hive-mcp looks the
   extension up and falls through to a nil carto-status when this ns
   isn't loaded (FOSS-only deployments)."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [hive-carto.resolve :as lazy]
            [hive-carto.runtime.ports :as ports]
            [hive-spi.memory.ports :as memory]
            [hive-spi.log.ports :as log]
            [hive-dsl.result :refer [rescue]]))

(def ^:private try-resolve
  "Re-export of `hive-carto.resolve/try-resolve`."
  #'lazy/try-resolve)

(defn- default-project-id
  "Lazy-resolve hive-carto.cartography.config/default-project-id.
   Falls back to literal \"hive-knowledge\" when the cartography config
   ns is unavailable."
  []
  (or (some-> (try-resolve 'hive-carto.cartography.config/default-project-id) deref)
      "hive-knowledge"))

(defn- scope-bucket
  "Lazy-resolve cartography.scope/resolve-scope -> the alias-set bucket vec
   for `scope`, or nil when cartography.scope is unavailable (FOSS-only /
   not loaded). Canonicalizes a path-form scope to the project-id's full
   bucket so the count matches regardless of scope form (kanban 502d598e)."
  [scope]
  (when-let [f (try-resolve 'hive-carto.cartography.scope/resolve-scope)]
    (rescue nil (:scopes (f scope)))))

(defn- lsp-up?
  "Check if LSP sidecar Docker container is running.
   Returns false on any failure (missing dep, Docker down, etc.)."
  []
  (if-let [f (try-resolve 'lsp-mcp.sidecar/sidecar-running?)]
    (try (boolean (f)) (catch Exception _ false))
    false))

(defn- carto-store-available?
  "Check if :carto memory store backend is registered."
  []
  (if-let [f (try-resolve 'hive-carto.cartography.vectordb-facade/available?)]
    (try (boolean (f)) (catch Exception _ false))
    false))

(def ^:dynamic *count-wait-ms*
  "How long catchup waits for a live count before answering from the cache.
   The count keeps running past it (see `refresh!`); a catchup is not held
   for it."
  2000)

(def ^:dynamic *count-deadline-ms*
  "The read deadline the background count runs under. The :carto store's own
   count answers in milliseconds, but a sealing layer that cannot prove a
   scope split exact walks and judges every row (hive-cloak VisibilityLayer
   walk-count): 93k rows took 16.2 s on 2026-11-09, past the 15 s read
   deadline, and the missed deadline OPENED the :carto breaker, refusing every
   carto read for a whole window. The count is a background chore, so it gets
   a deadline wide enough to finish instead of tripping the breaker."
  120000)

(def ^:dynamic *count-ttl-ms*
  "A cached count younger than this is reported without starting a new count."
  (* 10 60 1000))

(def ^:dynamic *now-ms*
  "Clock, rebindable in tests."
  (fn [] (System/currentTimeMillis)))

(def ^:dynamic *count-cache-path*
  "EDN file the last known counts persist to, so a fresh JVM can still report
   one with its age. nil keeps the cache in memory only."
  (str (System/getProperty "user.home") "/.local/state/hive-carto/catchup-count-cache.edn"))

(defonce ^:private count-cache
  ;; {project-id {:count n :at epoch-ms}}, loaded lazily from *count-cache-path*.
  (atom nil))

(defonce ^:private in-flight
  ;; {project-id promise}: at most one background count per project.
  (atom {}))

(defn- cache-map
  []
  (or @count-cache
      (let [loaded (or (rescue nil
                         (when-let [p *count-cache-path*]
                           (let [f (io/file p)]
                             (when (.exists f)
                               (let [m (edn/read-string (slurp f))]
                                 (when (map? m) m))))))
                       {})]
        (swap! count-cache #(or % loaded)))))

(defn- remember-count!
  [pid n]
  (cache-map)
  (let [m (swap! count-cache assoc pid {:count n :at (*now-ms*)})]
    (rescue nil
      (when-let [p *count-cache-path*]
        (let [f (io/file p)]
          (io/make-parents f)
          (spit f (pr-str m)))))
    m))

(defn- cached-count
  "The last known {:count :at} for `pid`, or nil."
  [pid]
  (get (cache-map) pid))

(defn- refresh!
  "Start (or join) the background count for `pid`. Answers a promise of
   {:count n} or {:error msg}. The count runs under *count-deadline-ms* on its
   own thread, so a caller that stops waiting neither cancels it nor charges
   the :carto breaker a missed deadline."
  [pid count-thunk]
  (let [p        (promise)
        [old _]  (swap-vals! in-flight (fn [m] (if (get m pid) m (assoc m pid p))))]
    (or (get old pid)
        (let [dl-var   (try-resolve 'hive-carto.cartography.vectordb-deadline/*read-deadline-ms*)
              deadline *count-deadline-ms*]
          (future
            (deliver p
                     (try
                       (let [n (if dl-var
                                 (with-bindings {dl-var deadline} (count-thunk))
                                 (count-thunk))]
                         (remember-count! pid n)
                         {:count n})
                       (catch Throwable e
                         (log/warn "carto background count failed:" (ex-message e))
                         {:error (ex-message e)})
                       (finally
                         (swap! in-flight dissoc pid)))))
          p))))

(defn- populated-probe
  "One id-only row read: true when the scope holds a carto snippet, false when
   it holds none. Milliseconds through every store layer (measured 11-21 ms),
   so readiness never waits on a count. Throws when the store does not answer."
  [query-fn pid scopes]
  (boolean (seq (if (seq scopes)
                  (query-fn :tags ["carto"] :project-ids scopes :limit 1 :output-fields ["id"])
                  (query-fn :tags ["carto"] :project-id pid :limit 1 :output-fields ["id"])))))

(defn- indexed-forms-count
  "Count carto snippets in the :carto store, cheaply and never at the cost of
   the :carto breaker.

   1. A one-row probe decides populated / empty (`populated-probe`).
   2. The exact count runs in the background (`refresh!`, single-flight,
      skipped while the cached count is younger than *count-ttl-ms*); catchup
      waits *count-wait-ms* for it and otherwise answers the last known count
      with its age.

   Returns a map:
     :count       live count, or nil when it was not answered in time
     :populated?  probe verdict (absent when the probe failed)
     :cached      {:count n :at ts :age-ms a} last known count, when any
     :pending?    true while a background count is still running
     :error       probe failure message (store not answering, breaker open)
     :unavailable? true when vectordb-facade cannot be resolved at all

   A failed count is never 0: the store-unavailable, query-failed and truly
   empty states stay distinct."
  [project-id]
  (let [count-fn (try-resolve 'hive-carto.cartography.vectordb-facade/count-entries)
        query-fn (try-resolve 'hive-carto.cartography.vectordb-facade/query-entries)]
    (if-not (and count-fn query-fn)
      {:count 0 :unavailable? true}
      (let [pid    (or project-id (default-project-id))
            scopes (scope-bucket pid)
            with-cache (fn [m]
                         (if-let [{:keys [count at]} (cached-count pid)]
                           (assoc m :cached {:count count :at at :age-ms (- (*now-ms*) at)})
                           m))
            probe  (try {:populated? (populated-probe query-fn pid scopes)}
                        (catch Exception e
                          (log/warn "carto indexed-forms probe failed:" (ex-message e))
                          {:error (ex-message e)}))]
        (cond
          (:error probe)
          (with-cache {:count nil :error (:error probe)})

          (not (:populated? probe))
          {:count 0 :populated? false}

          :else
          (let [cached (cached-count pid)
                fresh? (and cached (< (- (*now-ms*) (:at cached)) *count-ttl-ms*))]
            (if fresh?
              (with-cache {:count nil :populated? true})
              (let [p (refresh! pid #(if (seq scopes)
                                       (count-fn :tags ["carto"] :project-ids scopes)
                                       (count-fn :tags ["carto"] :project-id pid)))
                    r (deref p *count-wait-ms* ::pending)]
                (cond
                  (= ::pending r) (with-cache {:count nil :populated? true :pending? true})
                  (:count r)      {:count (:count r) :populated? true}
                  :else           (with-cache {:count nil :populated? true
                                               :count-error (:error r)}))))))))))

(defn- mismatch-info
  "Sentinel + active :carto backend via try-resolve. Nil when sentinel
   support is absent."
  []
  (when-let [cfg-fn (try-resolve 'hive-carto.cartography.config/resolve-cartography-config)]
    (when-let [read-fn (try-resolve 'hive-carto.cartography.sentinel/read!)]
      (rescue nil
        (let [path    (some-> (cfg-fn) :ok :sentinel-path)
              sent    (when path (read-fn path))
              store   (ports/invoke-or :memory/store nil :carto)
              active  (when store (rescue nil (:backend (memory/store-status store))))]
          {:sentinel-result sent :path path :active active})))))

(defn- last-scan-info
  "Extract last scan timestamp via the :carto/scan-state-snapshot extension.
   Falls back to direct `requiring-resolve` of
   `hive-carto.cartography.handlers.core/scan-state-snapshot` when the
   extension is not registered.
   Surfaces :scan-error from the top-level :error, or (when absent) from a
   finalized scan's :result :errors, so the catchup warning can carry the
   underlying message rather than a bare 'scan error'.
   :scan-result carries the last scan's INDEX-HEALTH keys (:degraded
   :warnings) beside its counts, so a source-only scan stays visible to a
   reader that never saw the scan command's own output.
  Returns {:last-scan-ts long :scan-status keyword} or nil."
  [project-id]
  (let [snapshot-fn (or (ports/invoke-or :extension/get nil
                                         :carto/scan-state-snapshot)
                        (try-resolve 'hive-carto.cartography.handlers.core/scan-state-snapshot))]
    (when snapshot-fn
      (try
        (let [state       (snapshot-fn (or project-id (default-project-id)))
              result-errs (seq (get-in state [:result :errors]))]
          (when state
            (cond-> {}
              (:status state)      (assoc :scan-status (name (:status state)))
              (:finished-at state) (assoc :last-scan-ts (:finished-at state))
              (:started-at state)  (assoc :started-at (:started-at state))
              (:result state)      (assoc :scan-result
                                          (select-keys (:result state)
                                                       [:snippets :files :edges
                                                        :degraded :warnings :analysis-failure]))
              (:needs-rescan state) (assoc :needs-rescan true)
              (:error state)       (assoc :scan-error (:error state))
              (and (not (:error state)) result-errs)
              (assoc :scan-error (apply str (interpose "; " result-errs))))))
        (catch Exception e
          (log/debug "carto last-scan-info failed:" (ex-message e))
          nil)))))

(defn- derive-readiness
  "Derive a readiness keyword + action-oriented hint + warnings vector
   from raw carto fields. Keys on actual state so callers don't have to
   parse prose.

   Readiness values:
     :lsp-down          — sidecar not up; structural-edit tasks will fail
     :store-unavailable — :carto backend not registered
     :query-error       — store registered but count-query threw (gRPC
                          overflow, backend timeout, etc.) — distinct
                          from :empty so callers can retry vs scan
     :error             — last scan errored
     :scanning          — scan currently running; forms may be partial
     :empty             — store reachable but indexed-forms=0 (scan required)
     :ready             — store populated and (if known) last scan succeeded"
  [{:keys [lsp-up? carto-store? indexed-forms indexed-forms-error
           indexed-forms-populated? indexed-forms-cached cached-age-ms
           scan-status scan-error mismatch-info]}]
  (let [status-kw (some-> scan-status keyword)
        ;; The one-row probe decides emptiness when it answered; a count that
        ;; is still running (nil) is NOT an empty store.
        empty?    (if (some? indexed-forms-populated?)
                    (not indexed-forms-populated?)
                    (or (nil? indexed-forms) (zero? indexed-forms)))
        cached    (when indexed-forms-cached
                    (str " Last known count: " indexed-forms-cached " forms, "
                         (quot (or cached-age-ms 0) 1000) "s ago."))
        sent-bk   (some-> mismatch-info :sentinel-result :ok :backend)
        active-bk (:active mismatch-info)]
    (cond
      (not lsp-up?)
      {:readiness :lsp-down
       :warnings  ["lsp-down — LSP sidecar not running; structural-edit tasks will fail. Start the sidecar or run `hive_mcp lsp up`."]
       :hint      "LSP sidecar down — structural-edit tasks will fail until it is started."}

      (not carto-store?)
      {:readiness :store-unavailable
       :warnings  ["carto-store unavailable — :carto memory store backend is not registered."]
       :hint      "Carto store backend not registered — no structural queries available."}

      indexed-forms-error
      {:readiness :query-error
       :warnings  [(str "carto query-entries failed — " indexed-forms-error
                        " — readiness unknown. Common causes: gRPC frame overflow on large stores (raise max-message-size), backend timeout, transport fault. Retry the query or inspect the backend before scanning."
                        cached)]
       :hint      (str "Carto store did not answer — live readiness unknown; do NOT assume :empty."
                       (or cached " No count cached yet."))}

      (or (= status-kw :error) scan-error)
      {:readiness :error
       :warnings  [(str "carto scan error"
                        (when scan-error (str " — " scan-error))
                        " — fix the underlying issue, then re-run carto scan :scope <dir>.")]
       :hint      "Last carto scan errored — re-run carto scan :scope <dir> after resolving the error."}

      (= status-kw :running)
      {:readiness :scanning
       :warnings  (if empty?
                    ["carto scan in progress — indexed-forms=0 until the scan finishes. Defer structural queries or wait for completion."]
                    [])
       :hint      "Carto scan in progress — structural queries may return partial results until it finishes."}

      (= :sentinel-corrupt (some-> mismatch-info :sentinel-result :error))
      {:readiness :store-unavailable
       :warnings  [(str "carto sentinel corrupt at " (:path mismatch-info) "; clear and rescan")]
       :hint      "Carto sentinel corrupt — clear-sentinel and rescan."}

      (and sent-bk active-bk (not= (name sent-bk) (name active-bk)))
      {:readiness :backend-mismatch
       :warnings  [(format "carto backend mismatch: sentinel=%s active=%s. Run `clear-sentinel` operator command or bring backend %s up." (name sent-bk) (name active-bk) (name sent-bk))]
       :hint      "Carto backend mismatch — sentinel pins different backend; clear-sentinel or bring pinned backend up."}

      empty?
      {:readiness :empty
       :warnings  ["carto empty — run carto scan :scope <dir> before structural queries (carto_refs, carto_deps, etc.)."]
       :hint      "Carto store empty — run carto scan :scope <dir> before any carto_* query."}

      :else
      {:readiness :ready
       :warnings  []
       :hint      (str "Carto store populated — structural queries should return results."
                       (when (and (nil? indexed-forms) cached)
                         (str " Live count still running;" cached)))})))

(defn get-status
  "Gather carto health status for the catchup block.

   Returns:
     {:lsp-up?                  bool
      :carto-store?             bool
      :indexed-forms            int or nil (nil while the live count has not
                                answered, or when the store did not answer)
      :indexed-forms-populated? bool or nil (one-row probe verdict)
      :indexed-forms-cached     int or nil (last known count)
      :cached-at                epoch ms of that count, or nil
      :cached-age-ms            its age, or nil
      :indexed-forms-pending?   true while a background count runs
      :indexed-forms-error      str or nil (the store did not answer)
      :last-scan-ts             long or nil
      :scan-status              str or nil
      :scan-result              map or nil
      :readiness                keyword (:ready :empty :scanning :error
                                         :lsp-down :store-unavailable :query-error)
      :warnings                 vector of strings — prominent, action-oriented
      :hint                     action-oriented message keyed to actual state}

   All fields are best-effort. The live count never holds a catchup for more
   than *count-wait-ms* and never charges the :carto breaker a missed read
   deadline (see `indexed-forms-count`); when it is not answered the last
   known count is reported with its age instead of nothing."
  [project-id]
  (let [scan-info (last-scan-info project-id)
        {:keys [count error populated? cached pending?]} (indexed-forms-count project-id)
        mi        (mismatch-info)
        base      (cond-> {:lsp-up?       (lsp-up?)
                           :carto-store?  (carto-store-available?)
                           :indexed-forms count
                           :mismatch-info mi}
                    (some? populated?) (assoc :indexed-forms-populated? populated?)
                    cached    (assoc :indexed-forms-cached (:count cached)
                                     :cached-at (:at cached)
                                     :cached-age-ms (:age-ms cached))
                    pending?  (assoc :indexed-forms-pending? true)
                    error     (assoc :indexed-forms-error error)
                    scan-info (merge scan-info))
        readiness (derive-readiness base)]
    (merge base readiness)))
