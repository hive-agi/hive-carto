;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.incremental-analysis
  "Kondo-first analysis for INCREMENTAL scans: kondo over the changed files,
   the whole-project LSP dump only as a time-boxed fallback, and the phase
   timer that reports where the wait went.

   Extracted from `hive-carto.cartography.scan` (an earlier bug report,
   second slice). The facade keeps delegating aliases at the original FQNs, so
   callers and tests that name `scan/<fn>` are unchanged."
  (:require [hive-contracts.registry :as contracts]
            [hive-dsl.result :as r]
            [hive-carto.cartography.scan.kondo-data :as kondo-data]
            [hive-carto.cartography.scan.parallel :as parallel]
            [hive-weave.parallel :as wp]
            [hive-weave.gate :as gate]
            [hive-carto.cartography.config :as carto-config]))

(def ^:private incremental-lsp-timeout-ms
  "How long an INCREMENTAL scan waits on the whole-project LSP dump when kondo
   could not answer for its files. The dump comes from a shared sidecar whose
   queue was measured at 300 s behind another worktree's job; an N-file sync
   must not inherit that wait. Override: CARTO_INCREMENTAL_LSP_TIMEOUT_MS."
  (or (r/rescue nil (some-> (System/getenv "CARTO_INCREMENTAL_LSP_TIMEOUT_MS")
                            parse-long))
      10000))

(defn timed!
  "Run (f), add its wall ms under k in the `timings` atom, return its value."
  [timings k f]
  (let [t0 (System/nanoTime)]
    (try (f)
         (finally
           (swap! timings update k (fnil + 0)
                  (quot (- (System/nanoTime) t0) 1000000))))))

(defn kondo-first-analysis
  "Incremental analysis over params' :files, kondo first.

   deps: {:kondo-fn (params -> analysis), :lsp-fn (params -> analysis),
          :timeout-ms long}.

   kondo answers for the changed files only. Only when it errors, or answers
   an empty analysis for a file set naming .clj members (an empty it cannot
   attribute must not become a confident zero), is the whole-project LSP
   dump consulted, and then for at most :timeout-ms. A dump that does not
   arrive in time does not fail the sync: the answer is an empty analysis
   tagged :lsp-deferred :timeout, the files still index their nodes through
   the off-disk outline path, and scan-files! withholds their hash
   certification so the next sync fills the edges in (the abandoned LSP
   request keeps warming the sidecar cache meanwhile). Same return contract
   as contracts/resolve-lsp-data plus :lsp-deferred and
   :analysis-timings {:kondo-ms n :lsp-wait-ms n}."
  [{:keys [kondo-fn lsp-fn timeout-ms]} {:keys [files] :as params}]
  (let [timings (atom {:kondo-ms 0 :lsp-wait-ms 0})
        k       (timed! timings :kondo-ms #(kondo-fn {:files files}))
        res     (if (or (:error k)
                        (and (empty? (:var-defs k))
                             (some kondo-data/clj-file? files)))
                  (timed! timings :lsp-wait-ms
                          (fn []
                            (let [fut (future (lsp-fn (select-keys params [:project-root])))
                                  res (deref fut (long timeout-ms) ::timeout)]
                              (if (= ::timeout res)
                                {:var-defs [] :call-graph [] :lsp-deferred :timeout}
                                res))))
                  k)]
    (assoc res :analysis-timings @timings)))

(defn- merge-analyses
  "Fold per-chunk analyses into one; the first chunk error wins."
  [results]
  (or (some #(when (or (parallel/error? %) (:error %))
               (if (parallel/error? %)
                 {:error :analysis/kondo-failed
                  :message (str (ex-message (::parallel/error %)))}
                 %))
            results)
      (reduce (fn [acc r] (merge-with into acc (select-keys r [:var-defs :call-graph :ns-graph])))
              {:var-defs [] :call-graph [] :ns-graph []}
              results)))

(def ^:private kondo-gate-timeout-ms
  "Longest wait for a kondo permit, and the budget of one chunk."
  120000)

(defn configured-kondo-permits
  "CartoConfig :kondo-permits (env CARTO_KONDO_PERMITS) when positive, else
   cores/2 (`parallel/default-parallelism`)."
  []
  (let [res (r/rescue nil (carto-config/resolve-cartography-config))
        n   (when (and res (r/ok? res)) (get-in res [:ok :kondo-permits]))]
    (if (and (int? n) (pos? n)) n (parallel/default-parallelism))))

(defonce ^:private kondo-gate
  (delay (gate/gate {:name       "carto-kondo"
                     :permits    (configured-kondo-permits)
                     :timeout-ms kondo-gate-timeout-ms})))

(defn default-kondo-gate
  "The process-wide kondo CPU gate: every chunk of every concurrent pass takes
   one of its permits, so N passes never run more kondo chunks at once than
   it admits."
  []
  @kondo-gate)

(defn- gated-chunk
  "(kondo-fn params) for CHUNK under a permit of GATE (nil = ungated). A
   throw, or no permit within the gate's timeout, is a declared error."
  [gate kondo-fn params chunk]
  (let [run #(kondo-fn (assoc params :files (vec chunk)))]
    (if gate
      (let [res (gate/gate-run gate run)]
        (if (r/ok? res)
          (:ok res)
          {:error :analysis/kondo-failed :message (pr-str (:error res))}))
      (try (run) (catch Throwable t {::parallel/error t})))))

(defn chunked-kondo
  "A kondo-fn that analyses FILES in chunks of CHUNK concurrently (CWF-2: a
   batch pass overlaps its analysis), each chunk under a permit of GATE (the
   process-wide `default-kondo-gate` in production; nil runs ungated, at most
   PARALLELISM in flight). One chunk, or a single file, runs on the caller's
   thread, still under a permit."
  ([kondo-fn parallelism chunk] (chunked-kondo kondo-fn parallelism chunk nil))
  ([kondo-fn parallelism chunk gate]
   (fn [{:keys [files] :as params}]
     (let [chunks (vec (partition-all (max 1 (long chunk)) files))
           width  (max 1 (long (if gate (:permits gate) parallelism)))]
       (if (<= (count chunks) 1)
         (if gate (gated-chunk gate kondo-fn params files) (kondo-fn params))
         (merge-analyses
          (wp/bounded-pmap {:concurrency (min width (count chunks))
                            :timeout-ms (* 2 kondo-gate-timeout-ms)
                            :fallback {:error :analysis/kondo-timeout
                                       :message "kondo chunk timed out"}}
                           (bound-fn* #(gated-chunk gate kondo-fn params %))
                           chunks)))))))

(defn kondo-first-lsp-data
  "Production `kondo-first-analysis`: kondo-data over the files, in parallel
   chunks for a batch behind the process-wide kondo gate, the contracts LSP
   dump bounded by `incremental-lsp-timeout-ms`."
  [params]
  (kondo-first-analysis {:kondo-fn   (chunked-kondo kondo-data/resolve-for-files
                                                    (parallel/default-parallelism) 4
                                                    (default-kondo-gate))
                         :lsp-fn     contracts/resolve-lsp-data
                         :timeout-ms incremental-lsp-timeout-ms}
                        params))
