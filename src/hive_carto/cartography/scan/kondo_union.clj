;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.kondo-union
  "Bounded static clj-kondo analysis and pure scan-result projections.
   `analyze` returns call edges and var definitions with a closed outcome;
   `report` summarizes that outcome, `merge-into-result` attaches it to a
   scan report. an earlier design decision."
  (:require [hive-carto.cartography.scan.kondo-data :as kondo-data]
            [hive-dsl.result :as r]
            [clojure.string :as str]))

(def ^:private default-timeout-ms
  "Timeout budget in milliseconds (default 120000; env override:
   CARTO_KONDO_UNION_TIMEOUT_MS). A timeout empties BOTH call-graph and
   var-defs halves and contributes a scan warning."
  (or (when-let [s (System/getenv "CARTO_KONDO_UNION_TIMEOUT_MS")]
        (r/rescue nil (Long/parseLong s)))
      120000))

(def Outcome
  "Malli schema of one pass's outcome. :status is a closed set: :ok, or why
   both halves are empty (:timeout | :error). :error names the resolver's own
   error, or :analysis/kondo-union-threw; :message is its text when known."
  [:map
   [:call-graph [:sequential :map]]
   [:var-defs [:sequential :map]]
   [:status [:enum :ok :timeout :error]]
   [:error {:optional true} :keyword]
   [:message {:optional true} :string]])

(defn- failed
  "The outcome of a pass that did not complete: both halves empty, :status
   saying why, plus the error keyword and message when there are any."
  [status error message]
  (cond-> {:call-graph [] :var-defs [] :status status}
    error   (assoc :error error)
    message (assoc :message message)))

(defn- row-path
  "Filesystem path of a kondo row's :file (a file:// URI or a bare path)."
  [f]
  (when f
    (let [s (str f)]
      (if (str/starts-with? s "file:")
        (.getPath (java.net.URI. s))
        s))))

(defn prefetch-enabled?
  "False only when CARTO_KONDO_PREFETCH is \"off\"/\"false\"/\"0\": the A/B
   switch for the concurrent kondo pass (perf ledger 20261023210111-5cef5deb,
   H0). `env` is the variable's value (nil when unset)."
  [env]
  (not (contains? #{"off" "false" "0"} (some-> env str/trim str/lower-case))))

(defn prefetch
  "Start the kondo resolve over `candidates` NOW, on its own thread, and
   return {:files #{path} :result future}. A full scan calls this BEFORE it
   blocks on the LSP sidecar, whose wait is pure latency (CARTO-SCAN-PERF:
   kondo over hive-carto's 1491 files measured 31.9s, and used to start only
   after that wait). Only clj files are kept; `analyze` reuses the result when
   it covers the files the scan finally indexes. Answers nil (no prefetch:
   `analyze` runs its own pass) when CARTO_KONDO_PREFETCH is off."
  [candidates resolve-fn]
  (when (prefetch-enabled? (System/getenv "CARTO_KONDO_PREFETCH"))
    (let [files      (vec (distinct (filter kondo-data/clj-file? (map str candidates))))
          resolve-fn (or resolve-fn kondo-data/resolve-for-files)]
      {:files  (set files)
       :result (future
                 (try (resolve-fn {:files files})
                      (catch Throwable t
                        {:error :analysis/kondo-union-threw :message (ex-message t)})))})))

(defn cancel-prefetch!
  "Release an unused prefetch (degraded path, early return)."
  [pf]
  (when-let [f (:result pf)] (future-cancel f)))

(defn- restrict-to
  "Keep only the rows of a raw resolve result whose file is in `paths`."
  [raw paths]
  (let [keep? #(contains? paths (row-path (:file %)))]
    (-> raw
        (update :var-defs #(filterv keep? %))
        (update :call-graph #(filterv keep? %)))))

(defn- prefetched-resolve
  "A resolve-fn answering from prefetch `pf` when it covers every clj file
   asked for. kondo analyses each file on its own, so restricting rows to the
   requested files equals a fresh pass over them. Otherwise nil: the caller
   runs a fresh pass."
  [pf files]
  (when pf
    (let [wanted (set (filter kondo-data/clj-file? (map str files)))]
      (when (every? (:files pf) wanted)
        (fn [_]
          (let [raw @(:result pf)]
            (if (:error raw) raw (restrict-to raw wanted))))))))

(defn analyze
  "Run one bounded clj-kondo pass over `files` (non-clj files ignored).
   Returns Outcome {:call-graph [...] :var-defs [...] :status :ok|:timeout|:error}.
   `enrich-fn` transforms call edges; definitions remain kondo rows. No clj
   files yields empty halves with :ok. Timeout cancels the future; timeout,
   resolver error or throw yields empty halves, :error/:message when known.
   Never throws. `opts`: :resolve-fn defaults to kondo-data/resolve-for-files;
   :timeout-ms defaults to 120000 or CARTO_KONDO_UNION_TIMEOUT_MS;
   :prefetched is a `prefetch` handle, reused (restricted to `files`) when it
   covers every clj file in `files`, else ignored for a fresh pass."
  [files enrich-fn {:keys [resolve-fn timeout-ms prefetched]}]
  (let [resolve-fn (or (prefetched-resolve prefetched files)
                       resolve-fn kondo-data/resolve-for-files)
        budget     (or timeout-ms default-timeout-ms)
        fut        (future
                     (try
                       (let [{:keys [call-graph var-defs error message]}
                             (resolve-fn {:files files})]
                         (if error
                           (failed :error error message)
                           {:call-graph (enrich-fn call-graph)
                            :var-defs   (vec var-defs)
                            :status     :ok}))
                       (catch Throwable t
                         (failed :error :analysis/kondo-union-threw (ex-message t)))))
        res        (deref fut budget ::timeout)]
    (if (= ::timeout res)
      (do (future-cancel fut)
          (failed :timeout nil nil))
      res)))

(defn report
  "Pure scan-report slice for an `analyze` Outcome. Always returns
   {:kondo-union {:status kw :error? kw :message? str} :warning str|nil}.
   Non-:ok outcomes name the loss of call sites and protocol method
   definitions in the warning. an earlier design decision."
  [outcome]
  (let [summary (select-keys outcome [:status :error :message])
        status  (:status summary)]
    {:kondo-union summary
     :warning   (when-not (= :ok status)
                  (str "clj-kondo union pass did not complete ("
                       (name (or status :unknown))
                       (when-let [e (:error summary)] (str ", " e))
                       (when-let [m (:message summary)] (str ": " m))
                       "): no kondo call sites were unioned and no protocol"
                       " method definitions were recovered"))}))

(defn merge-into-result
  "Merge a kondo pass report into a full scan result. Adds :kondo-union on
   every path and appends the pass warning to :warnings when non-nil.
   Accepts the scan result and the value returned by `report`; preserves
   existing warnings and other result keys."
  [scan-result {:keys [kondo-union warning]}]
  (cond-> (assoc scan-result :kondo-union kondo-union)
    warning (update :warnings (fnil conj []) warning)))
