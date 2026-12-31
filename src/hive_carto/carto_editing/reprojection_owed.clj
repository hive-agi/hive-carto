;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)
(ns hive-carto.carto-editing.reprojection-owed
  "Files whose KG re-projection a NON-commit write still owes.

   write-form, insert-form and delete-form land through :file/write and
   re-project through :carto/snippet-stale and :carto/edges-dirty. Those
   writes create no ActionCommit, so a re-projection that fails (its
   projection lock timed out) left no :commit/reproject-scope marker and
   `commit/reconcile-unreprojected-commits!` never saw it: the KG silently
   kept the old bytes. This store is that marker for them, keyed by canonical
   path: {path {:file :scope :since :reason}}.

   `mark` and `clear` are pure over the state; `mark!`, `clear!`, `owed?`
   and `owed` are the boundary over one process-local atom. A successful
   re-projection of a file (`commit/refresh-carto-kg!`) clears it, and
   reconcile re-projects whatever is still owed."
  (:require [hive-carto.carto-editing.file-guard :as fg]
            [malli.core :as m]))

(def OwedEntry
  "One owed re-projection."
  [:map {:closed true}
   [:file :string]
   [:scope {:optional true} [:maybe :string]]
   [:since :int]
   [:reason {:optional true} [:maybe :string]]])

(def OwedState
  "Canonical path -> its owed entry."
  [:map-of :string OwedEntry])

(defn mark
  "STATE with FILE owed. An entry already owed keeps its original :since, so
   the age of a debt is never reset by a second failure."
  [state {:keys [file scope since reason]}]
  (let [k (fg/canonical-path file)]
    (update state k
            (fn [prior]
              (cond-> {:file k :since (or (:since prior) since)}
                (or scope (:scope prior)) (assoc :scope (or scope (:scope prior)))
                reason                    (assoc :reason reason))))))

(defn clear
  "STATE with none of FILES owed."
  [state files]
  (apply dissoc state (map fg/canonical-path files)))

(defonce ^:private owed-files (atom {}))

(defn mark!
  "Record that FILE's re-projection is owed, with why."
  [file scope reason]
  (when (and file (not= "" (str file)))
    (swap! owed-files mark {:file (str file) :scope (some-> scope str)
                            :since (System/currentTimeMillis)
                            :reason (some-> reason str)})))

(defn clear!
  "FILES no longer owe a re-projection."
  [files]
  (when (seq files)
    (swap! owed-files clear (keep #(when (and % (not= "" (str %))) (str %)) files))))

(defn owed?
  "Whether FILE still owes a re-projection."
  [file]
  (boolean (and file (contains? @owed-files (fg/canonical-path file)))))

(defn owed
  "Every owed entry, oldest first."
  []
  (vec (sort-by :since (vals @owed-files))))

(defn reset-for-test!
  "Forget every owed entry."
  []
  (reset! owed-files {}))

(m/=> mark [:=> [:cat OwedState [:map [:file :string] [:since :int]]] OwedState])

(m/=> clear [:=> [:cat OwedState [:sequential :string]] OwedState])
