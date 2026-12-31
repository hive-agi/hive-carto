;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.git.area.store
  "Boundary adapter for IFormSpans over carto's scoped snippet query."
  (:require [clojure.string :as str]
            [hive-carto.cartography.repository.granular :as granular]
            [hive-carto.cartography.vectordb-facade :as db]
            [hive-carto.git.area.domain :as domain]
            [hive-carto.git.area.port :as port]
            [hive-carto.structural :as structural]
            [hive-dsl.result :as r]
            [hive-carto.cartography.config :as config]
            [hive-carto.cartography.worktree :as wt]))

(def ^:private row-limit 2000)

(defn query-file
  "Scoped file-tag lookup. In a linked worktree, untouched files inherit the
   parent's index under its MAIN checkout path; only reuse those rows when the
   two files' bytes still agree. nil means the store could not answer."
  ([scope abs-path]
   (query-file scope abs-path
               (fn [pid path]
                 (db/query-entries :type "snippet"
                                   :tags ["carto" (str "file:" path)]
                                   :project-id pid :limit row-limit))))
  ([scope abs-path query]
   (let [own (query scope abs-path)]
     (if-let [{:keys [parent-id main-dir worktree-dir]}
              (config/worktree-of-path abs-path)]
       (if (or (nil? own) (seq own))
         own
         (let [parent-path (wt/rebase-path worktree-dir main-dir abs-path)]
           (when-not (= (slurp abs-path) (slurp parent-path))
             (throw (ex-info "Worktree differs from inherited parent index"
                             {:scope scope :file abs-path})))
           (query parent-id parent-path)))
       own))))

(defn- line-count [abs-path]
  (count (str/split-lines (slurp abs-path))))

(defrecord CartoFormSpans [query-rows count-lines outline-file]
  port/IFormSpans
  (spans-of [_ scope abs-path]
    (r/try-effect* :git-area/spans-unavailable
      (let [entries (query-rows scope abs-path)]
        (when (or (nil? entries) (>= (count entries) row-limit))
          (throw (ex-info "File query absent or truncated"
                          {:scope scope :file abs-path})))
        (let [rows (->> entries (keep granular/snippet-row) vec)
              lines (count-lines abs-path)]
          (when (or (neg? lines)
                    (some (fn [{:keys [qn line]}]
                            (or (not (string? qn)) (str/blank? qn)
                                (not (integer? line)) (not (<= 1 line lines))))
                          rows))
            (throw (ex-info "Incomplete or stale indexed form rows"
                            {:scope scope :file abs-path})))
          ;; No indexed rows are trustworthy only after the outline verifies
          ;; that this really is an empty file, not an unscanned namespace.
          (when (empty? rows)
            (let [outline (outline-file abs-path)]
              (when (or (not (map? outline))
                        (not (sequential? (:forms outline)))
                        (seq (:forms outline)))
                (throw (ex-info "File has no measurable indexed forms"
                                {:scope scope :file abs-path})))))
          (domain/form-spans rows lines))))))

(defn ->carto-form-spans
  "Production adapter. Optional supplied readers support isolated conformance
   tests without rebinding a global store or replacing production vars."
  ([] (->CartoFormSpans query-file line-count
                       (fn [path] (structural/outline {:file path}))))
  ([query-rows count-lines outline-file]
   (->CartoFormSpans query-rows count-lines outline-file)))
