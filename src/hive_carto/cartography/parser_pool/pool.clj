;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.parser-pool.pool
  "ParserPool record — N workers fed by a single bounded core.async chan.

   Backpressure: producers block on `submit!` when the chan buffer fills,
   so phase-1 collect can drive at parser throughput without unbounded
   memory growth. Default buffer = 4 × worker-count.

   Submitting `(submit-batch! pool file-ns)` fans the file map across
   workers and returns a sequence of [reply-ch ParseJob] pairs that the
   caller fans in. We keep the caller in control of result aggregation
   so the pool stays orthogonal to scan-phase shape."
  (:require [clojure.core.async :as async :refer [chan close! <!!]]
            [hive-spi.log.ports :as log]
            [hive-carto.cartography.parser-pool.protocol :as p]
            [hive-carto.cartography.parser-pool.job :as job]
            [hive-carto.cartography.parser-pool.worker :as worker]))

;; =============================================================================
;; Defaults
;; =============================================================================

(def ^:private default-worker-count
  "Parse threads the shared pool runs. Half the cores, capped at 6: the pool
   lives in the JVM every agent's reads run in, and parsing is pure CPU, so an
   uncapped pool on a large host turns every scan into a stall for everyone
   else. HIVE_CARTO_PARSER_WORKERS overrides it."
  (or (some-> (System/getenv "HIVE_CARTO_PARSER_WORKERS") parse-long (max 1))
      (max 1 (min 6 (long (/ (.availableProcessors (Runtime/getRuntime)) 2))))))

(defn- default-buffer-size [worker-count] (* 4 worker-count))

;; =============================================================================
;; Stats
;; =============================================================================

(defn- snapshot
  "Pure: derive stats map from counters atom + worker vec."
  [counters workers]
  (let [{:keys [submitted completed errors]} @counters]
    {:workers   (count workers)
     :in-flight (- submitted completed)
     :submitted submitted
     :completed completed
     :errors    errors}))

;; =============================================================================
;; ParserPool record (IParserPool impl)
;; =============================================================================

(defrecord ParserPool [in-ch workers counters drained?]
  p/IParserPool
  (submit! [_ job]
    (when @drained?
      (throw (ex-info "Parser pool drained — refusing submit" {:job job})))
    (swap! counters update :submitted inc)
    (async/>!! in-ch job)
    (:reply-ch job))

  (stats [_] (snapshot counters workers))

  (drain! [_this]
    (when (compare-and-set! drained? false true)
      (close! in-ch)
      (doseq [w workers]
        (worker/await-stop! w 5000)))
    (snapshot counters workers)))

;; =============================================================================
;; Constructor
;; =============================================================================

(defn make-pool
  "Build and start a ParserPool.
     :worker-count   — N (default (.availableProcessors)/2)
     :buffer-size    — chan buffer (default 4 × N)
     :outline-fn     — required: {:file path} → outline-map
     :signature-fn   — required: form → string"
  [{:keys [worker-count buffer-size outline-fn signature-fn]
    :or   {worker-count default-worker-count}}]
  (when-not outline-fn
    (throw (ex-info "make-pool requires :outline-fn" {})))
  (when-not signature-fn
    (throw (ex-info "make-pool requires :signature-fn" {})))
  (let [buf      (or buffer-size (default-buffer-size worker-count))
        in-ch    (chan buf)
        counters (atom {:submitted 0 :completed 0 :errors 0})
        workers  (mapv (fn [i]
                         (worker/start!
                          {:worker-id    i
                           :in-ch        in-ch
                           :outline-fn   outline-fn
                           :signature-fn signature-fn
                           :counters     counters}))
                       (range worker-count))]
    (log/info "parser-pool started" {:workers worker-count :buffer buf})
    (->ParserPool in-ch workers counters (atom false))))

;; =============================================================================
;; Batch dispatch helper
;; =============================================================================

(defn submit-batch!
  "Submit a {file-path ns-name} map to the pool. Returns a vec of
   reply channels in submission order. Caller is responsible for
   draining them and aggregating results.

   Each reply-ch carries exactly one ParseResult."
  [pool file-ns]
  (let [chs (transient [])]
    (doseq [[fp ns-name] file-ns]
      (let [reply-ch (chan 1)
            job      (job/->job fp ns-name (random-uuid) reply-ch)]
        (p/submit! pool job)
        (conj! chs reply-ch)))
    (persistent! chs)))

(defn collect-batch!
  "Drain a vec of reply-chs returned by `submit-batch!`. Returns
     {:entries merged-map :errors [str]}
   Worker bumps :completed/:errors counters as results are emitted; this
   fn is a pure aggregator over the reply chans."
  [_pool reply-chs]
  (loop [chs (seq reply-chs)
         entries (transient {})
         errors  (transient [])]
    (if-not chs
      {:entries (persistent! entries)
       :errors  (persistent! errors)}
      (let [result (<!! (first chs))]
        (if (job/ok? result)
          (recur (next chs)
                 (reduce-kv assoc! entries (:entries result))
                 errors)
          (recur (next chs)
                 entries
                 (conj! errors
                        (str (:file result) ": " (:detail result)))))))))

