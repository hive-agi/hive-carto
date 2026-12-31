;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
(ns hive-carto.cartography.graph-freshness
  "Read-side freshness of Carto's stored graph, independent of result rows."
  (:require [clojure.java.io :as io]
            [hive-carto.artisan.action-algebra.store :as journal]
            [hive-carto.carto-editing.reprojection-owed :as owed]
            [hive-carto.cartography.config :as config]
            [hive-carto.cartography.slots :as slots]
            [hive-dsl.result :refer [rescue]]))

(defn- path-of [file]
  (.toPath (.getCanonicalFile (io/file file))))

(defn- owed-in-scope? [{:keys [file scope]} asked]
  (let [root (io/file asked)]
    (if (.isAbsolute root)
      (.startsWith (path-of file) (path-of asked))
      (= asked (when scope
                 (config/owner-scope-of-file (config/canonical-project-id scope) file))))))

(defn scope-health
  "Project graph write health and distinct pending files for the asked scopes.
   The action log is only read when already open; this path never opens stores."
  [scopes]
  (let [health (slots/graph-write-health)
        scopes (mapv config/resolve-scope-or-pwd scopes)
        debts (into (owed/owed) (rescue [] (journal/owed-graph-files)))
        files (->> debts
                   (filter (fn [entry]
                             (some #(rescue false (owed-in-scope? entry %)) scopes)))
                   (sort-by :since)
                   (reduce (fn [acc entry]
                             (if (contains? acc (:file entry)) acc
                                 (assoc acc (:file entry) entry))) {})
                   vals
                   (sort-by (juxt :since :file))
                   vec)]
    (assoc health :store :carto :owed-files files)))

(defn timestamp [ms]
  (when ms (str (java.time.Instant/ofEpochMilli ms))))

(defn notice [scopes]
  (let [{:keys [last-write-at stuck-since owed-files]} (scope-health scopes)
        oldest (:since (first owed-files))
        ;; A newer transaction on another file cannot date this stale scope.
        as-of (when (and last-write-at (or (not oldest) (<= last-write-at oldest)))
                (timestamp last-write-at))]
    (when (or stuck-since (seq owed-files))
      (str "graph as of " (or as-of "unknown") ", " (count owed-files)
           " files of this scope newer"))))
