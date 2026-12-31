;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.read.neighbors
  "Shared :depends-on neighbor primitive — the single edge-reading core under
   `carto-callers` (incoming), `carto-callees` (outgoing), and the `KGSource`
   ReferenceSource adapter (via carto-callers). Directional duplication lived in
   two near-identical `*-rows` fns; it lives here once, keyed by direction."
  (:require [hive-carto.carto-editing.protocols :as cp]
            [hive-carto.artisan.carto.read.resolve :as resolve]
            [hive-carto.artisan.carto.read.edge-helpers :as edges]))

(defn neighbor-rows-of-ids
  "Neighbor rows in `dir` (:in | :out) of a whole set of entry `ids` at once:
   ONE edge read over all of them and ONE snippet batch for every neighbor,
   projected exactly as `neighbor-rows` projects a single qn's. An edge
   between two of `ids` is not a neighbor. [] for no ids.

   This is what lets a breadth-first walk (impact) expand a level in two
   round-trips instead of three per node. A neighbor the snippet batch
   answered for but did not return (a dangling edge target) is projected as
   unresolved without a per-id read; see `edges/prefetched-row`."
  [dir ids {:keys [scope relation]}]
  (let [ids (into [] (comp (remove nil?) (distinct)) ids)]
    (if (empty? ids)
      []
      (let [by-id        (or (case dir
                               :in  (edges/batch-get-edges-to   ids scope)
                               :out (edges/batch-get-edges-from ids scope))
                             {})
            incident     (edges/union-edges by-id ids)
            neighbor-key (case dir :in :kg-edge/from :out :kg-edge/to)
            id-set       (set ids)
            prefetched   (edges/prefetch-entries
                          (into [] (comp (keep neighbor-key) (remove id-set) (distinct))
                                incident))]
        (edges/select-neighbors incident
                                {:relation     (or relation :depends-on)
                                 :neighbor-key neighbor-key
                                 :id-set       id-set
                                 :edge->row-fn (fn [nid conf]
                                                 (edges/prefetched-row prefetched edges/edge->row
                                                                       nid conf scope))})))))

(def default-edge-reader
  "The live edge-reading seam `neighbor-rows` uses unless a caller injects its
   own. Vars, not fn values, so the live fn is dereferenced at call time."
  {:edges-to   #'edges/batch-get-edges-to
   :edges-from #'edges/batch-get-edges-from
   :prefetch   #'edges/prefetch-entries
   :edge->row  #'edges/edge->row})

(defn neighbor-rows
  "Resolve `qn` and return its neighbor rows in `dir` (:in | :out) as
   [{:qn :id :file :line :confidence}] — select-neighbors order, carrying any
   :carto/dropped truncation meta. nil when `qn` has no carto entry, so callers
   can distinguish a miss (attach :carto/no-carto) from an empty neighbor set.

   :in reads edges pointing TO the qn and projects each edge's :from; :out reads
   edges FROM the qn and projects each edge's :to.

   Neighbor snippets are prefetched in one batch (`:prefetch`). An id the batch
   returned is projected from it; an id the batch ANSWERED for but did not
   return (a dangling edge target, e.g. an external var) is projected as an
   unresolved row with no further read; only when the batch could not answer
   (unavailable, or a `:prefetch` stub that does not vouch for itself, see
   `edges/prefetch-entries`) does an id fall back to the per-id `:edge->row`.

   `:relation` in params selects the edge kind, defaulting to :depends-on
   (callers/callees). `:implements` with dir :in is the implemented-by query —
   the reverse direction the stored graph has no index for, which is why it has
   to come through here rather than a hand-written datalog at each call site.

   Seams (DIP): `resolve-fn` (qn scope -> resolved | nil) defaults to the live
   carto qn resolver; `edge-reader` is a map of
   {:edges-to (ids scope -> {id [edge]}) :edges-from (same)
    :prefetch (ids -> {id entry}) :edge->row (nid conf scope -> row)},
   merged over `default-edge-reader`, so a test can stub any subset."
  ([dir params]
   (neighbor-rows dir params
                  (fn [qn scope] (cp/resolve-qn resolve/default-resolver qn scope))))
  ([dir params resolve-fn]
   (neighbor-rows dir params resolve-fn {}))
  ([dir {:keys [qn scope relation]} resolve-fn edge-reader]
   (when-let [resolved (resolve-fn qn scope)]
     (let [{:keys [edges-to edges-from prefetch edge->row]}
           (merge default-edge-reader edge-reader)
           entry-ids    (edges/entry-ids-of resolved)
           by-id        (or (case dir
                              :in  (edges-to   entry-ids scope)
                              :out (edges-from entry-ids scope))
                            {})
           incident     (edges/union-edges by-id entry-ids)
           neighbor-key (case dir :in :kg-edge/from :out :kg-edge/to)
           id-set       (set entry-ids)
           prefetched   (prefetch
                         (into [] (comp (keep neighbor-key) (remove id-set) (distinct))
                               incident))]
       (edges/select-neighbors incident
                               {:relation     (or relation :depends-on)
                                :neighbor-key neighbor-key
                                :id-set       id-set
                                :edge->row-fn (fn [nid conf]
                                                (edges/prefetched-row prefetched edge->row
                                                                      nid conf scope))})))))
