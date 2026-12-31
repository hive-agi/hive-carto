;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.heap-pressure
  "Confirm a hard heap reading at the bounded-batch boundary.

   Runtime used heap includes dead objects awaiting a young collection. G1
   can grow its nursery past the default 92% hard watermark on a 2 GB heap;
   aborting on that reading drops a scan whose live set fits comfortably.
   Reclaim once, then apply the SAME watermarks to a fresh snapshot. No loop,
   no raised limit: a live set that remains hard still aborts."
  (:require [hive-cache.mem-guard :as mem-guard]))

(def ^:private reclaim-backoff-ms
  "How long a hard reading waits before it is re-sampled. Garbage awaiting a
   young collection is cleared by the collector's own schedule, which the
   other agents in the shared JVM keep driving. Same bound as the old
   pre-scope heap-gate poll."
  250)

(defn- await-reclamation!
  "Back off so the collector can clear dead objects on its own schedule.
   Never requests a collection: under G1 an explicit one is a stop-the-world
   full GC for every agent in hive-mcp (see no-explicit-gc-test)."
  []
  (Thread/sleep (long reclaim-backoff-ms)))

(defn check
  "Check pressure; confirm a hard heap reading once after reclamation.
   Sustained GC thrashing still aborts immediately: it is evidence that the
   collector already tried. A retry starts a fresh overhead window so the
   back-off itself cannot masquerade as sustained thrashing.
   Effects are per-call dependencies. The default reclaim only waits for the
   collector, never forces one; a still-hard reading safely aborts, rather
   than looping or raising the watermarks."
  ([prev watermarks]
   (check prev watermarks mem-guard/check await-reclamation!))
  ([prev watermarks sample-fn reclaim-fn]
   (let [first-check (sample-fn prev watermarks)
         thrashing? (>= (double (or (:gc-overhead first-check) 0.0))
                         (double (or (:gc-overhead-frac watermarks)
                                     (:gc-overhead-frac mem-guard/default-watermarks))))]
     (if (and (mem-guard/should-abort? (:level first-check))
              (not thrashing?))
       (do (reclaim-fn)
           (sample-fn nil watermarks))
       first-check))))
