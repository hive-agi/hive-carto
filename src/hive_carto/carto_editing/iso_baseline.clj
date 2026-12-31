;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.iso-baseline
  "Give the isomorphism gate a baseline BEFORE the write lands.

   The gate reads each anchor's call edges from the KG as the pre-refactor
   graph, rescans, and charges every edge that appears only afterwards as
   new. An anchor whose rows exist but whose edges were never projected (a
   namespace just moved, a re-projection still deferred) has an empty
   baseline, so every call it ALREADY made reads as added and the edit is
   rolled back. Measured: 30 move-namespace ops, then a rewrite over the
   moved directory, rolled back listing pre-existing calls as new-edges
   (an earlier bug report, hypothesis 20261007202134-3f3b7b3b).

   The files are still the ORIGINAL bytes at this point, so rescanning the
   files of baseline-less anchors records exactly the pre-refactor edges the
   gate needs. Best effort: a failed refresh is reported and the gate keeps
   its own abstention rules; it never blocks the edit by itself.

   Strata: `baseline-gaps` is pure; `refresh-baseline!` is the boundary, its
   effects behind the `*edge-census*` and `*rescan!*` ports."
  (:require [malli.core :as m]
            [hive-carto.resolve :as lazy]
            [hive-spi.log.ports :as log]))

;; =============================================================================
;; Promote (pure)
;; =============================================================================

(def Census
  "What the KG holds for the anchors before the write."
  [:map
   [:anchors [:set :string]]
   [:resolved [:set :string]]
   [:outgoing [:map-of :string :int]]])

(defn baseline-gaps
  "Anchors the KG holds no usable baseline for: no row at all, or a row with
   no outgoing call edge. Sorted vector."
  [{:keys [anchors resolved outgoing]}]
  (into []
        (comp (filter (fn [qn] (or (not (contains? resolved qn))
                                   (zero? (get outgoing qn 0)))))
              (distinct))
        (sort anchors)))

(m/=> baseline-gaps [:=> [:cat Census] [:vector :string]])

;; =============================================================================
;; Ports
;; =============================================================================

(defn- default-census
  "KG census of `anchors` under `project-id` -> Census."
  [anchors project-id]
  (let [resolve-qn (lazy/try-resolve 'hive-carto.artisan.carto.read.resolve/resolve-qn-raw)
        edges-from (lazy/try-resolve 'hive-carto.artisan.carto.read.edge-helpers/batch-get-edges-from)
        qn->id     (into {}
                         (keep (fn [qn]
                                 (when-let [id (some-> resolve-qn (#(% qn project-id)) :entry-id)]
                                   [qn id])))
                         anchors)
        out-by-id  (or (when edges-from (edges-from (set (vals qn->id)) project-id)) {})]
    {:anchors  (set anchors)
     :resolved (set (keys qn->id))
     :outgoing (into {}
                     (map (fn [[qn id]]
                            [qn (count (filter #(= :depends-on (:kg-edge/relation %))
                                               (get out-by-id id)))]))
                     qn->id)}))

(defn- default-rescan!
  "Rescan `files` under `project-id` through the scan entry point."
  [files project-id]
  (if-let [scan! (lazy/try-resolve 'hive-carto.cartography.scan/scan-files!)]
    (scan! {:scope project-id :files (vec files)})
    {:errors ["scan entry point unresolved"]}))

(def ^:dynamic *edge-census*
  "Port: (anchors project-id) -> Census. Read at call time."
  #'default-census)

(def ^:dynamic *rescan!*
  "Port: (files project-id) -> scan result. Read at call time."
  #'default-rescan!)

;; =============================================================================
;; Boundary
;; =============================================================================

(defn refresh-baseline!
  "When any anchor lacks a baseline, rescan `files` (still the pre-write
   bytes) so the gate's pre-graph is real.

   `:scope` is resolved to a project-id lazily, so carto-editing keeps no
   load-time edge into cartography (`:project-id` wins when given).

   -> {:gaps [qn...] :refreshed? bool :rescan result-or-nil :error str?}"
  [{:keys [anchor-qns files scope project-id]}]
  (try
    (let [pid  (or project-id
                   (some-> (lazy/try-resolve 'hive-carto.cartography.config/resolve-scope-or-pwd)
                           (#(% scope))))
          gaps (baseline-gaps (*edge-census* (set anchor-qns) pid))]
      (if (and (seq gaps) (seq files))
        (let [res (*rescan!* files pid)]
          (log/info "iso baseline refreshed before write:" (count gaps)
                    "anchor(s) had no pre-edge baseline;" (count files) "file(s) rescanned")
          {:gaps gaps :refreshed? (not (seq (:errors res))) :rescan res})
        {:gaps gaps :refreshed? false :rescan nil}))
    (catch Exception e
      (log/warn "iso baseline refresh failed; the gate keeps its own rules:" (ex-message e))
      {:gaps [] :refreshed? false :rescan nil :error (ex-message e)})))
