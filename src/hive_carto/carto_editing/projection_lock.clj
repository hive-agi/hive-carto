;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)
(ns hive-carto.carto-editing.projection-lock
  "Per-file ordering of KG re-projections: a striped table of locks keyed by
   canonical path, separate from file-guard's WRITE locks.

   A re-projection holds the locks of its files from the moment it reads
   them to its KG write, so two re-projections of one file never interleave
   and the later one's rows are the ones left standing.

   Lock order: a caller may take a projection lock while holding a write
   lock, never a write lock while holding a projection lock. The holders,
   `commit/refresh-carto-kg!`, the post-write pass and the write path's
   snippet and edge re-projection (`propagation/supersede-snippets!`,
   `propagation/handle-edges-dirty`), take no write lock, so the order holds.

   Stripes are acquired in ascending order, as file-guard's are, so two
   re-projections naming overlapping files in any order cannot deadlock.
   Locks are reentrant per thread."
  (:require [hive-carto.carto-editing.file-guard :as fg]
            [hive-carto.cartography.slots :as slots])
  (:import [java.util.concurrent TimeUnit]
           [java.util.concurrent.locks ReentrantLock]))

(def stripe-count
  "Number of projection lock stripes."
  256)

(defonce ^:private stripes
  (vec (repeatedly stripe-count #(ReentrantLock. true))))

(def ^:dynamic *lock-timeout-ms*
  "Upper bound on the wait for one projection lock. A re-projection that
   cannot get its lock in time fails, and its commit stays owed."
  120000)

(defn stripe-plan
  "Ascending, distinct stripe indices of FILES' canonical paths."
  [files]
  (->> files
       (keep (fn [f] (when-not (or (nil? f) (= "" (str f)))
                       (Math/floorMod (.hashCode (fg/canonical-path f)) (int stripe-count)))))
       distinct
       sort
       vec))

(defn disk-hashes
  "FileHashes of FILES as they are on disk now: {canonical-path hash-or-nil}."
  [files]
  (into {}
        (keep (fn [f] (when-not (or (nil? f) (= "" (str f)))
                        [(fg/canonical-path f) (fg/file-hash f)])))
        files))

(defn with-projection-locks*
  "Call F holding the projection lock of every file in FILES, released in
   reverse order afterwards. Throws ex-info :carto/projection-locked when a
   lock is not acquired within `*lock-timeout-ms*`; nothing stays held then."
  [files f]
  (let [timeout-ms *lock-timeout-ms*
        held       (java.util.ArrayDeque.)]
    (slots/check-graph-write!)
    (try
      (doseq [i (stripe-plan files)]
        (let [^ReentrantLock lock (nth stripes i)]
          (if (.tryLock lock (long timeout-ms) TimeUnit/MILLISECONDS)
            (.push held lock)
            (throw (ex-info (str "KG re-projection of " (vec files)
                                 " waited " timeout-ms " ms for its projection lock")
                            {:error :carto/projection-locked :files (vec files)})))))
      (f)
      (finally
        (while (not (.isEmpty held))
          (.unlock ^ReentrantLock (.pop held)))))))
