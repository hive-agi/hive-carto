;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.apply.interceptors.errors
  "Error-assembly and failure classification for the carto-editing
   interceptor pipeline.

   Thin shims on top of hive-carto.carto-editing.errors (the closed
   :carto/* ADT) that know how to:

   - Wrap an enrichment fallback value when the :after-phase future misses
     its budget (:carto/enrich-truncated).
   - Build a write-conflict Result when the pre-write disk hash disagrees
     with the caller-provided :expected-hash (:carto/write-conflict).

   Split out of interceptors.clj so the interceptor bodies read as pure
   data-flow without inline cerr/* bookkeeping."
  (:require [hive-carto.carto-editing.errors :as cerr]
            [hive-carto.carto-editing.write-diff :as wdiff]
            [hive-spi.log.ports :as log]
            [malli.core :as m]))

;; =============================================================================
;; Enrichment truncation (:after carto-enrich)
;; =============================================================================

(defn wrap-enrich-truncated
  "Attach a :carto/enrich-truncated Result to a fallback enrichment map and
   record it in the carto-editing-status last-results atom. Cancels the
   in-flight future and logs a warning.

   Returns the enrichment map with the Result attached via cerr/attach-result."
  [enrichment file-path budget-ms snippet-count fut]
  (let [err (cerr/carto-err :carto/enrich-truncated
                            {:file          file-path
                             :budget-ms     budget-ms
                             :snippet-count snippet-count
                             :stage         :enrich})]
    (future-cancel fut)
    (cerr/record-result! :enrich err)
    (log/warn "carto-enrich: truncated after" budget-ms
              "ms for" file-path "(" snippet-count "snippets)")
    (cerr/attach-result enrichment err)))

(def Future
  "The in-flight enrichment future the caller timed out on."
  [:fn {:error/message "a future"} future?])

(m/=> wrap-enrich-truncated
  [:=> [:cat [:maybe :map] [:maybe :string] :int :int Future] [:maybe :map]])

(defn record-enrich-ok!
  "Record a :carto/ok Result for a successful enrichment pass."
  [file-path mode enrichment]
  (cerr/record-result! :enrich
                       (cerr/carto-ok
                        {:file       file-path
                         :mode       mode
                         :form-count (:form-count enrichment)})))

(m/=> record-enrich-ok! [:=> [:cat [:maybe :string] :any [:maybe :map]] :any])

;; =============================================================================
;; Write-conflict detection (:before carto-resolve)
;; =============================================================================

(defn wrap-write-conflict
  "Build a :carto/write-conflict Result for an expected-hash mismatch, record
   it in the last-results atom, and log a warning.

   Returns the conflict-info map (the same map built by
   write-diff/build-conflict-info) for the caller to attach into ctx."
  [target-file expected-hash old-hash old-outline]
  (let [conflict (wdiff/build-conflict-info
                  target-file expected-hash old-hash old-outline)
        err      (cerr/carto-err :carto/write-conflict conflict)]
    (cerr/record-result! :carto-resolve err)
    (log/warn "carto-resolve: write conflict on" target-file
              "expected" expected-hash "actual" old-hash)
    conflict))

(def ConflictInfo
  "`write-diff/build-conflict-info`: the caller-facing write-conflict payload."
  [:map
   [:ok [:= false]]
   [:conflict? [:= true]]
   [:expected-hash :any]
   [:actual-hash :any]
   [:disk-diff :string]
   [:changed-forms [:vector :string]]
   [:hint :string]])

(m/=> wrap-write-conflict
  [:=> [:cat [:maybe :string] :any :any [:maybe :map]] ConflictInfo])
