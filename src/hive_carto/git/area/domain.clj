;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.git.area.domain
  "Pure promotion and pipeline for mapping new-side hunk ranges to forms."
  (:require [malli.core :as m]))

;; Local, deliberately narrow validation slice of the shared AreaDiff value.
;; Additional keys belong to hive-git; carto neither owns nor removes them.
(def LineRange [:map [:start nat-int?] [:count nat-int?]])
(def Hunk [:map [:hunk/old LineRange] [:hunk/new LineRange]
           [:hunk/lines [:vector [:tuple [:enum :ctx :add :del] :string]]]
           [:hunk/forms {:optional true} [:vector :string]]])
(def FileChange [:map [:change/status [:enum :added :modified :deleted :renamed
                                      :copied :type-changed :unmerged :untracked :ignored]]
                 [:change/path :string]
                 [:change/hunks {:optional true} [:vector Hunk]]])
(def AreaDiff [:map [:diff/repo :string]
               [:diff/from [:map [:area/kind [:enum :head :index :worktree :stash
                                               :stage/base :stage/ours :stage/theirs]]]]
               [:diff/to [:map [:area/kind [:enum :head :index :worktree :stash
                                             :stage/base :stage/ours :stage/theirs]]]]
               [:diff/changes [:vector FileChange]]])

(defn valid-area-diff?
  "Validate only the fields carto consumes, not hive-git's entire schema."
  [value]
  (m/validate AreaDiff value))

(defn form-spans
  "Sorted [{:qn :start :end}] for one file's carto rows.

   The scanner stores :line, not :end-line, on snippet entries. Like
   portability_frontier/form-spans, derive an end from the next distinct
   start minus one, and the last end from the file's line count. Intervening
   comments belong to the preceding form. Same-line registrations share
   a span. An absent ns row cannot be inferred from later definitions."
  [rows last-line]
  (let [ordered (->> rows
                     (filter (fn [{:keys [qn line]}]
                               (and (string? qn) (seq qn)
                                    (integer? line) (pos? line))))
                     (sort-by (juxt :line :qn))
                     distinct
                     vec)]
    (mapv (fn [{:keys [qn line]}]
            (let [next-line (some (fn [row]
                                    (when (> (:line row) line) (:line row)))
                                  ordered)]
              {:qn qn :start line
               :end (max line (if next-line (dec next-line) last-line))}))
          ordered)))

(defn forms-touching
  "Qualified forms overlapping a 1-based git new-side range. For count zero,
   select the containing form; otherwise the first form starting at/after the
   insertion point. No forms is a measured empty result."
  [spans {:keys [start count]}]
  (if (zero? count)
    (if-let [containing (first (filter #(<= (:start %) start (:end %)) spans))]
      [(:qn containing)]
      (if-let [next-form (first (filter #(>= (:start %) start) spans))]
        [(:qn next-form)]
        []))
    (->> spans
         (filter #(and (<= (:start %) (+ start count -1))
                       (>= (:end %) start)))
         (map :qn)
         distinct
         vec)))

(defn changed-ranges
  "Collapse changed new-side lines and deletion points into ranges. Context
   advances the cursor but cannot attribute a form to this hunk."
  [hunk]
  (let [points (loop [pos (get-in hunk [:hunk/new :start])
                      lines (:hunk/lines hunk)
                      marked []]
                 (if-let [[kind _] (first lines)]
                   (recur (if (= kind :del) pos (inc pos))
                          (rest lines)
                          (if (= kind :ctx) marked (conj marked [pos kind])))
                   marked))]
    (reduce (fn [ranges [pos kind]]
              (if (and (= kind :add) (= :add (:kind (peek ranges)))
                       (= pos (+ (:start (peek ranges)) (:count (peek ranges)))))
                (update-in ranges [(dec (count ranges)) :count] inc)
                (conj ranges {:start pos :count (if (= kind :del) 0 1)
                              :kind kind})))
            [] points)))

(defn annotate-change
  "Attribute changed new-side positions, never context, to forms."
  [spans change]
  (if (contains? change :change/hunks)
    (update change :change/hunks
            (fn [hunks]
              (mapv (fn [hunk]
                      (assoc hunk :hunk/forms
                             (if (= :deleted (:change/status change))
                               []
                               (->> (changed-ranges hunk)
                                    (mapcat #(forms-touching spans %))
                                    distinct vec))))
                    hunks)))
    change))
