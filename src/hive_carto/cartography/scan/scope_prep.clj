;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.scope-prep
  "HIGH-durability project prep for `scan-files!` (CWF-2, design
   20261217161513-1c5b1c7b item 1): source-path sync, dependency entries and
   macro-grammar registration depend on the project's configuration, not on
   the source file a pass projects. Each runs once per (stage, project dir,
   config hash, provider) and is answered from memory until a config file
   changes (`scope-roots/config-hash`). A source-only revision never
   revalidates them.

   A provider that throws is not cached: the next pass runs it again."
  (:require [hive-carto.cartography.scope-roots :as scope-roots]))

(defonce ^:private cache (atom {}))

(def ^:private max-entries
  "Bound on cached prep answers. A provider that is not equal across calls (a
   fresh closure per pass) misses every time; the bound keeps such a caller
   from growing the cache without limit."
  256)

(defn once!
  "(f) once per [STAGE PROJECT-DIR config-hash PROVIDER]; later calls answer
   the cached value. PROVIDER names the implementation (the port or fn) so
   two providers never share an answer; a caller whose prep fills a store
   that can be reset under it (the macro-grammar registry, the sidecar dump)
   passes [impl token], the token naming that store's state, so a reset or
   reload redoes the prep. A value that throws is not cached."
  [stage project-dir provider f]
  (let [k   [stage project-dir (scope-roots/config-hash project-dir) provider]
        hit (get @cache k ::absent)]
    (if (= ::absent hit)
      (let [v (f)]
        (swap! cache (fn [m] (assoc (if (>= (count m) max-entries) {} m) k v)))
        v)
      hit)))

(defn forget-dir!
  "Drop every cached prep answer of PROJECT-DIR (a full scan, a purge or a
   scope reset redoes the prep from scratch). nil PROJECT-DIR drops all.
   Returns nil."
  [project-dir]
  (swap! cache (fn [m] (if (nil? project-dir)
                         {}
                         (into {} (remove (fn [[k _]] (= project-dir (second k)))) m))))
  nil)

(defn note-tree-misses
  "RESPONSE with a warning when the pass declined N project-tree repairs."
  [response n]
  (if (and (map? response) (pos? (long n)))
    (update response :warnings (fnil conj [])
            (str "scope resolution skipped " n
                 " project-tree rescan(s) inside the KG pass (resolve the scope from its manifest)"))
    response))

(defn reset-for-test! [] (reset! cache {}))
