;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.parallel
  "Bounded, order-preserving parallel map for the CPU-bound collect phase
   (CARTO-SCAN-LATENCY, an earlier bug report).

   The outline parse is CPU-bound (measured 6.8 ms/file single-threaded,
   0.06 ms/file of it IO), so a rescan gains from spreading it over cores.
   `bounded-pmap` runs at most `n` calls at once on a pool it owns for the
   duration of the call (never `pmap`'s unbounded chunked lookahead),
   returns results in input order, and never throws: a throwing call answers
   `{::error throwable}` in its slot, so one bad file cannot discard the
   batch. Each call runs with the caller's dynamic bindings (`bound-fn*`), so
   a KG pass's flags (`scope-roots/*tree-repair?*`) reach the pool threads."
  (:import [java.util.concurrent Callable ExecutorService Executors Future
            ThreadFactory]
           [java.util.concurrent.atomic AtomicInteger]))

(defn default-parallelism
  "cores / 2, at least 1. The collect parse is not a scan's only CPU
   consumer: the kondo union pass, the edge collectors, GC and the
   request/embed threads share the machine, so a cores-1 pool oversubscribes
   it (perf ledger 20261023210111-5cef5deb, H0)."
  []
  (max 1 (quot (.availableProcessors (Runtime/getRuntime)) 2)))

(def min-parallel-items
  "Below this many items `bounded-pmap` runs on the caller's thread: a pool's
   start/stop and hand-off cost more than a handful of ~7 ms parses, and an
   N-file sync typically names 1-10 files (perf ledger H0)."
  16)

(defn error?
  "True when a `bounded-pmap` slot holds a captured throwable."
  [x]
  (and (map? x) (contains? x ::error)))

(defn- daemon-factory ^ThreadFactory []
  (let [n (AtomicInteger. 0)]
    (reify ThreadFactory
      (newThread [_ r]
        (doto (Thread. ^Runnable r (str "carto-collect-" (.incrementAndGet n)))
          (.setDaemon true))))))

(defn bounded-pmap
  "(f x) for every x in `xs`, at most `n` in flight, results in input order.
   A throwing call yields {::error t} in its slot. With n <= 1 or fewer than
   `min-parallel-items` items, runs on the caller's thread (no pool is
   created)."
  [n f xs]
  (let [xs   (vec xs)
        n    (long (min (max 1 (long n)) (max 1 (count xs))))
        safe (bound-fn* (fn [x] (try (f x) (catch Throwable t {::error t}))))]
    (if (or (<= n 1) (< (count xs) (long min-parallel-items)))
      (mapv safe xs)
      (let [^ExecutorService pool (Executors/newFixedThreadPool (int n) (daemon-factory))]
        (try
          (let [futs (mapv (fn [x] (.submit pool ^Callable (fn [] (safe x)))) xs)]
            (mapv (fn [^Future fut] (.get fut)) futs))
          (finally (.shutdownNow pool)))))))
