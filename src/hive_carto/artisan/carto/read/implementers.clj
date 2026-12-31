;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.read.implementers
  "carto-implementers: INCOMING :implements edges — who implements this
   protocol. The reverse of `carto-implements` (what X implements), composed
   over the shared `neighbors/neighbor-rows` primitive with dir :in."
  (:require [hive-carto.carto-editing.errors :as cerr]
            [hive-carto.artisan.carto.read.resolve :as resolve]
            [hive-carto.artisan.carto.read.edge-helpers :as edges]
            [hive-carto.artisan.carto.read.neighbors :as neighbors]))

(defn row->impl-row
  "Project a neighbor row into the `carto-implementers` shape: `:qn` is the
   implementing form (defrecord / deftype / reify / extend site), mirrored as
   `:impl-qn` beside `carto-implements`' `:protocol-qn`. Pure."
  [row]
  (cond-> {:qn      (:qn row)
           :impl-qn (:qn row)
           :id      (:id row)
           :file    (:file row)
           :line    (:line row)}
    (:col row) (assoc :col (:col row))))

(defn implementer-rows
  "Pure composition: incoming :implements neighbor rows of `qn`, projected via
   `row->impl-row` and keeping select-neighbors' truncation meta. nil when the
   qn has no carto entry. `resolve-fn` / `edge-reader` are the
   `neighbors/neighbor-rows` seams; nil `resolve-fn` = the live resolver."
  [{:keys [qn scope]} resolve-fn edge-reader]
  (let [params {:qn qn :scope scope :relation :implements}]
    (when-let [rows (if resolve-fn
                      (neighbors/neighbor-rows :in params resolve-fn (or edge-reader {}))
                      (neighbors/neighbor-rows :in params))]
      (with-meta (mapv row->impl-row rows) (meta rows)))))

(defn carto-implementers
  "Return incoming :implements edges for protocol `qn` as
   [{:qn :impl-qn :file :line}]. Empty vec + ::cerr/result meta
   (:carto/no-carto) when the qn has no carto entry.

   Opts `:resolve-fn` / `:edge-reader` are injectable seams (DIP) forwarded to
   `neighbors/neighbor-rows`; omitted = the live resolver and edge reads."
  [{:keys [qn scope resolve-fn edge-reader]}]
  (resolve/run-budgeted
   :carto-implementers
   (fn []
     (if-let [rows (implementer-rows {:qn qn :scope scope} resolve-fn edge-reader)]
       (cerr/attach-result rows
                           (cerr/carto-ok (merge {:qn qn :count (count rows)}
                                                 (edges/truncation-info rows))))
       (cerr/attach-result
        []
        (cerr/carto-err :carto/no-carto {:qn qn :project-id scope}))))
   []))
