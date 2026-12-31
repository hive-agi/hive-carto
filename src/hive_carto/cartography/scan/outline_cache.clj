;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.outline-cache
  "Scan-lifetime outline cache: one structural outline per file per scan.

   A full scan outlines every clj file TWICE without it: once in the kondo
   pass (`kondo-data/outline-form-spans`, caller attribution) and once in the
   parser pool (snippet collection). Both ask the same question of the same
   bytes, and the outline is a pure function of the file. Measured on the
   bench fixture (ledger 20261023210111-5cef5deb, H3): the span re-outline was
   10.9% of cold-scan CPU and 28% of its allocation.

   Lifecycle. `with-scan-cache` opens the cache for the dynamic extent of one
   scan and clears it at the end (refcounted, so overlapping scans share it
   and the last one out clears it). With no scan open every fn here is a
   plain pass-through: a sync, a detector, a test never caches.

   Producers and consumers.
     `outline`       lookup-or-compute; stores the result. The kondo pass,
                     which runs first (it is prefetched during the LSP wait).
     `take-outline`  lookup-and-REMOVE, else compute without storing. The
                     parser pool, the last reader of a file in a scan, so an
                     entry lives only from the kondo pass to its parse.

   Key = [absolute path, mtime, length]: a file rewritten mid-scan misses and
   is outlined afresh from its new bytes, never served a stale outline.

   Bounded: at most `max-entries` outlines are held (CARTO_OUTLINE_CACHE_MAX,
   default 4096); past it a result is returned uncached, i.e. the old cost,
   never an error. Never caches nil or an {:error ..} outline."
  (:require [hive-carto.structural :as structural])
  (:import [java.io File]))

(def ^:private default-max-entries 4096)

(defn max-entries
  "Entry cap: CARTO_OUTLINE_CACHE_MAX when it parses to a long >= 0."
  []
  (or (some-> (System/getenv "CARTO_OUTLINE_CACHE_MAX") parse-long (max 0))
      default-max-entries))

(defonce ^:private state
  ;; {:open n :entries {key outline} :hits n :misses n}
  (atom {:open 0 :entries {} :hits 0 :misses 0}))

(defn- open? [] (pos? (long (:open @state))))

(defn- file-key
  "[abs-path mtime length] for a path string, or nil when it is not a file."
  [path]
  (when (string? path)
    (let [f (File. ^String path)]
      (when (.isFile f)
        [(.getAbsolutePath f) (.lastModified f) (.length f)]))))

(defn- cacheable? [o] (and (map? o) (not (:error o))))

(defn- compute [outline-fn params] (outline-fn params))

(defn outline
  "Outline for params {:file path} (structural/outline's contract), served
   from the scan cache when open. Stores a fresh, error-free result while
   under the cap. `outline-fn` defaults to structural/outline."
  ([params] (outline structural/outline params))
  ([outline-fn params]
   (let [k (when (open?) (file-key (:file params)))]
     (if-not k
       (compute outline-fn params)
       (if-let [hit (get-in @state [:entries k])]
         (do (swap! state update :hits inc) hit)
         (let [o   (compute outline-fn params)
               cap (max-entries)]
           (swap! state (fn [s]
                          (cond-> (update s :misses inc)
                            (and (cacheable? o) (pos? (long (:open s)))
                                 (< (count (:entries s)) cap))
                            (assoc-in [:entries k] o))))
           o))))))

(defn take-outline
  "Like `outline` but REMOVES a cached entry it serves and never stores:
   for the last reader of a file in a scan (the parser pool)."
  ([params] (take-outline structural/outline params))
  ([outline-fn params]
   (let [k (when (open?) (file-key (:file params)))]
     (if-let [hit (when k
                    (let [[old _] (swap-vals! state
                                              (fn [s]
                                                (if (contains? (:entries s) k)
                                                  (-> s (update :entries dissoc k)
                                                      (update :hits inc))
                                                  s)))]
                      (get-in old [:entries k])))]
       hit
       (compute outline-fn params)))))

(defn stats
  "{:open n :size n :hits n :misses n} — observability and tests."
  []
  (let [s @state]
    {:open (:open s) :size (count (:entries s)) :hits (:hits s) :misses (:misses s)}))

(defn open!
  "Enter a scan. Returns nil."
  []
  (swap! state update :open inc)
  nil)

(defn close!
  "Leave a scan; the last one out drops every entry. Returns nil."
  []
  (swap! state (fn [s]
                 (let [n (max 0 (dec (long (:open s))))]
                   (if (zero? n)
                     {:open 0 :entries {} :hits (:hits s) :misses (:misses s)}
                     (assoc s :open n)))))
  nil)

(defmacro with-scan-cache
  "Run body with the outline cache open; it is closed (and, when no other
   scan holds it, cleared) however body exits."
  [& body]
  `(do (open!)
       (try ~@body
            (finally (close!)))))
