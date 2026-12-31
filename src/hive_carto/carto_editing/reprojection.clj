;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)
(ns hive-carto.carto-editing.reprojection
  "Pure judgement of one KG re-projection: what its scan reported, settled
   against the file hashes it read before and found after, and whether that
   settled report counts as success.

   One rule for every caller that may clear a commit's owed
   :commit/reproject-scope marker (append-action-commit!, the post-write
   pass, reconcile-unreprojected-commits!, merge): a re-projection succeeded
   only when its report is a map with no :errors, no :needs-rescan and no
   :superseded files. A truthy report alone is not success."
  (:require [clojure.string :as str]
            [malli.core :as m]))

(def FileHashes
  "{canonical-path sha256-or-nil} of the files a re-projection read."
  [:map-of :string [:maybe :string]])

(defn drift
  "Files whose hash moved between BEFORE and AFTER (both FileHashes),
   sorted. Empty when every file still holds the bytes the projection read."
  [before after]
  (->> (into (set (keys before)) (keys after))
       (remove (fn [f] (= (get before f) (get after f))))
       sort
       vec))

(defn settle
  "The scan REPORT settled against the hashes the projection read (BEFORE)
   and the hashes on disk once its KG write was done (AFTER). A file that
   moved on in between marks the report :superseded with those files: its
   KG rows describe bytes that are no longer the file's. A non-map report is
   returned as it is."
  [report before after]
  (let [moved (drift before after)]
    (if (and (map? report) (seq moved))
      (assoc report :superseded moved)
      report)))

(defn failure
  "Why a settled re-projection REPORT is not a success, or nil when it is.
   A file the scan failed to collect (:collect-errors) was not re-projected,
   whatever the other counts say."
  [report]
  (cond
    (not (map? report))
    "KG re-projection did not complete"

    (seq (:superseded report))
    (str "KG re-projection projected superseded bytes of "
         (str/join ", " (:superseded report))
         "; the newer write's own pass or reconcile converges")

    (seq (:errors report))
    (str "KG re-projection reported errors: " (str/join "; " (map str (:errors report))))

    (seq (:collect-errors report))
    (str "KG re-projection could not collect: "
         (str/join "; " (map str (:collect-errors report))))

    (:needs-rescan report)
    "KG re-projection needs a rescan"

    :else nil))

(defn succeeded?
  "True exactly when `failure` finds nothing wrong with REPORT."
  [report]
  (nil? (failure report)))

(m/=> drift [:=> [:cat FileHashes FileHashes] [:vector :string]])

(m/=> settle [:=> [:cat :any FileHashes FileHashes] :any])

(m/=> failure [:=> [:cat :any] [:maybe :string]])

(m/=> succeeded? [:=> [:cat :any] :boolean])
