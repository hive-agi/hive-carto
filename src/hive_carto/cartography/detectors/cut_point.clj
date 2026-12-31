;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.detectors.cut-point
  "Pick the cut point of an extract-stage proposal for a defn source.

   A cut point is a zero-based path of non-trivia child indices from the outer
   form. Candidates are values `{:path .. :depth .. :lines ..}`; a picker orders
   them, drops whole-body cuts and takes the first one that
   `derive/extract-stage-bodies` accepts.

   `nesting-cut-point` and `body-loc-cut-point` answer a Result of the path;
   an error names why a source has no cut point."
  (:require [hive-carto.artisan.action-algebra.derive :as derive]
            [hive-carto.artisan.action-algebra.select :refer [sole]]
            [hive-carto.artisan.action-algebra.zip :refer [children head-sym single-form]]
            [hive-carto.cartography.detectors.zip-forms :refer [nests?]]
            [hive-dsl.result :as r]
            [rewrite-clj.zip :as z]
            [hive-carto.artisan.action-algebra.defn-form :as defn-form]))

;; =============================================================================
;; Promote - root -> candidate values
;; =============================================================================

(defn- quoted?
  "True when `loc` is quoted data, which holds no expression position."
  [loc]
  (or (contains? #{:quote :syntax-quote} (z/tag loc))
      (= 'quote (head-sym loc))))

(defn- nesting-candidates
  "Every nesting form below `root`, as {:path :depth}, in source order. Depth
   counts nesting forms from `root` down to and including the candidate."
  [root]
  (letfn [(walk [loc path depth]
            (when-not (quoted? loc)
              (let [nested? (nests? loc)
                    depth'  (if nested? (inc depth) depth)
                    here    (when (and nested? (seq path))
                              [{:path path :depth depth'}])]
                (into (vec here)
                      (mapcat (fn [[idx child]] (walk child (conj path idx) depth')))
                      (map-indexed vector (children loc))))))]
    (walk root [] 0)))

(defn- lines-of
  "Source lines spanned by `loc`; 0 when its node carries no position."
  [loc]
  (let [{:keys [row end-row]} (meta (z/node loc))]
    (if (and (nat-int? row) (nat-int? end-row) (>= end-row row))
      (inc (- end-row row))
      0)))

(defn- expression-candidates
  "Every list form below `root`, as {:path :lines}, in source order."
  [root]
  (letfn [(walk [loc path]
            (into (if (and (seq path) (= :list (z/tag loc)))
                    [{:path path :lines (lines-of loc)}]
                    [])
                  (mapcat (fn [[idx child]] (walk child (conj path idx))))
                  (map-indexed vector (children loc))))]
    (walk root [])))

;; =============================================================================
;; Promote - the defn layout: which cuts would swallow a whole body
;; =============================================================================

(defn- whole-body-paths
  "Paths of body forms that are their arity's only body form."
  [root]
  (into #{} (keep (comp :path sole :body)) (defn-form/arities root)))

(defn- whole-body-cut?
  "True when `candidate` cuts the only body form of an arity, so extraction
   would replace the whole body instead of splitting it."
  [whole-body-paths {:keys [path]}]
  (contains? whole-body-paths path))

;; =============================================================================
;; Pipeline - order, filter, accept
;; =============================================================================

(defn- deepest-first
  "`candidates` (in source order) ordered by depth, deepest first. Equal depths
   keep source order."
  [candidates]
  (sort-by (comp - :depth) candidates))

(defn- largest-first [candidates]
  (sort-by (juxt (comp - :lines) (comp count :path) :path) candidates))

(defn- lowering
  "extract-stage's answer for `source` at `candidate`'s path: {:ok ..} or
   {:error :message}, with `:path` added."
  [source {:keys [path]}]
  (assoc (derive/extract-stage-bodies {:source source :cut-point path}) :path path))

(defn- first-accepted-path
  "Result of the path of the first of `candidates` that is not a whole-body
   cut and that extract-stage accepts for `source`. Error
   `:cut-point/none-accepted`, whose `:cause` is the first candidate's
   extract-stage refusal (with its `:path`), nil when no candidate was tried."
  [source root candidates]
  (let [whole-bodies (whole-body-paths root)
        tried (->> candidates
                   (remove #(whole-body-cut? whole-bodies %))
                   (map #(lowering source %)))]
    (if-let [accepted (first (filter :ok tried))]
      (r/ok (:path accepted))
      (r/err :cut-point/none-accepted {:cause (first tried)}))))

(defn- pick
  "Result of the cut-point path for `source`: candidates from `candidates-of`
   ordered by `order`. Errors: `:source/unreadable`, `:source/not-one-form`,
   `:cut-point/none-accepted` (see `first-accepted-path`)."
  [source candidates-of order]
  (r/let-ok [root (single-form source)]
    (first-accepted-path source root (order (candidates-of root)))))

;; =============================================================================
;; Boundary
;; =============================================================================

(defn nesting-cut-point
  "Result of the cut point of the deepest nesting form of `source` that
   extract-stage accepts. Equal depths keep source order; quoted data is
   skipped. Errors as `pick`."
  [source]
  (pick source nesting-candidates deepest-first))

(defn body-loc-cut-point
  "Result of the cut point of the largest list form (by source lines) of
   `source` that extract-stage accepts. Equal sizes prefer the shallower, then
   the earlier form. Errors as `pick`."
  [source]
  (pick source expression-candidates largest-first))
