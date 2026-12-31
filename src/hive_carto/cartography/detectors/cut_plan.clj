;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.detectors.cut-plan
  "Plan the cuts of an extract-stage proposal for a defn source, measured.

   A plan is a vector of cuts `{:cut-point path :cut-end? i}`, applied in
   order, each path addressing the source the earlier cuts left. Every
   candidate is lowered with `derive/extract-stage-bodies` and the result is
   re-measured, so a plan reports what the defn and each stage would weigh:
   `{:cuts :before :after :stages :lifted-lines :low-value?}`.

   The defn's shape picks the strategy through the open multimethod
   `plan-cuts` (dispatch `body-shape`): `:nested` cuts the subform that best
   lowers nesting, again until the defn is within `:nesting-depth`; `:flat`
   splits a long flat body into contiguous runs of its forms.

   A plan is `:low-value?` when it neither brings the defn within budget nor
   lowers its nesting by `min-nesting-gain`."
  (:require [hive-carto.artisan.action-algebra.defn-form :as defn-form]
            [hive-carto.artisan.action-algebra.derive :as derive]
            [hive-carto.artisan.action-algebra.zip :refer [children head-sym single-form]]
            [hive-carto.cartography.detectors.complexity :as complexity]
            [hive-carto.cartography.detectors.zip-forms :refer [nests?]]
            [hive-dsl.result :as r]
            [malli.core :as m]
            [rewrite-clj.zip :as z]))

;; =============================================================================
;; Policy
;; =============================================================================

(def min-nesting-gain
  "Nesting levels a plan must remove, when it does not reach the budget, to
   count as worth applying."
  2)

(def ^:private max-cuts
  "Most cuts one plan proposes."
  4)

(def ^:private max-candidates
  "Most candidate cut points lowered per planning step."
  60)

(def ^:private min-loc-gain
  "Lines a cut must remove from the defn to count when it lowers no nesting."
  5)

;; =============================================================================
;; Promote - measure and candidates
;; =============================================================================

(defn- measure
  "The Metrics of `source`, or nil when it does not read."
  [source]
  (:ok (complexity/metrics-of source)))

(defn- quoted?
  "True when `loc` is quoted data."
  [loc]
  (contains? #{:quote :syntax-quote} (z/tag loc)))

(defn- nesting-paths
  "Paths of every nesting form below `root` outside quoted data, in source
   order."
  [root]
  (letfn [(walk [loc path]
            (when-not (quoted? loc)
              (into (if (and (seq path) (nests? loc)) [path] [])
                    (mapcat (fn [[idx child]] (walk child (conj path idx))))
                    (map-indexed vector (children loc)))))]
    (walk root [])))

(defn- whole-body?
  "True when `cut` lifts every body form of an arity of `root`."
  [root {:keys [cut-point cut-end]}]
  (some (fn [{:keys [body]}]
          (let [paths (mapv :path body)]
            (or (and (nil? cut-end) (= [cut-point] paths))
                (and cut-end (= (first paths) cut-point)
                     (= (peek (peek paths)) cut-end)
                     (= (pop cut-point) (pop (peek paths)))))))
        (defn-form/arities root)))

(defn- lowered
  "`cut` lowered on `source` and measured: {:cut :proposed :after :stage
   :lifted-lines}, or nil when extract-stage refuses it."
  [source cut taken]
  (when-let [ok (:ok (derive/extract-stage-bodies (assoc cut :source source :taken taken)))]
    (let [after (measure (:proposed ok))
          stage (measure (:helper-body ok))]
      (when (and after stage)
        {:cut cut :proposed (:proposed ok) :after after :stage stage
         :stage-name (:stage-name ok) :lifted-lines (:lifted-lines ok)}))))

;; =============================================================================
;; Pipeline - shape dispatch
;; =============================================================================

(defn- body-forms
  "Body form locs of the only arity of `root`, or nil for a multi-arity defn."
  [root]
  (let [[arity & more] (defn-form/arities root)]
    (when (and arity (nil? more)) (mapv :loc (:body arity)))))

(defn body-shape
  "Shape key of the defn `source` against `thresholds`: `:flat` when its only
   arity has several body forms and is within the nesting limit, else
   `:nested`. Dispatch value of `plan-cuts`."
  [source thresholds]
  (let [root (:ok (single-form source))
        metrics (measure source)]
    (if (and root metrics
             (<= (:nesting-depth metrics) (:nesting-depth thresholds))
             (< 1 (count (body-forms root))))
      :flat
      :nested)))

(defmulti plan-cuts
  "Plan steps {:cuts :proposed :stages} for the defn `source` within
   `thresholds`, by `body-shape`. An open set: register a shape with
   `defmethod`."
  (fn [source thresholds] (body-shape source thresholds)))

(defn- cost
  "How far a step leaves its defn and its worst stage over the nesting
   `limit`, stage overshoot counting double, then the defn's lines."
  [limit {:keys [after stage]}]
  [(+ (max 0 (- (:nesting-depth after) limit))
      (* 2 (max 0 (- (:nesting-depth stage) limit))))
   (:nesting-depth after)
   (:body-loc after)])

(defn- better?
  "True when step `s` improves on the defn `metrics`."
  [metrics {:keys [after]}]
  (or (< (:nesting-depth after) (:nesting-depth metrics))
      (<= (+ (:body-loc after) min-loc-gain) (:body-loc metrics))))

(defn- best-nesting-step
  "The cheapest acceptable single cut of `source` under `limit`, or nil."
  [source limit taken]
  (let [root (:ok (single-form source))
        metrics (measure source)]
    (when (and root metrics)
      (->> (nesting-paths root)
           (take max-candidates)
           (map (fn [p] {:cut-point p}))
           (remove #(whole-body? root %))
           (keep #(lowered source % taken))
           (filter #(better? metrics %))
           (sort-by #(cost limit %))
           first))))

(defn- greedy
  "Steps from `source` while `next-step` (source, taken-names) answers one
   and `done?` (metrics) is false, at most `max-cuts`."
  [source next-step done?]
  (loop [src source steps []]
    (let [metrics (measure src)
          step (when (and metrics (< (count steps) max-cuts) (not (done? metrics)))
                 (next-step src (set (map :stage-name steps))))]
      (if step
        (recur (:proposed step) (conj steps step))
        steps))))

(defmethod plan-cuts :nested
  [source thresholds]
  (let [limit (:nesting-depth thresholds)]
    (greedy source
            (fn [src taken] (best-nesting-step src limit taken))
            #(<= (:nesting-depth %) limit))))

(defn- run-cuts
  "Contiguous runs of the body `forms` (locs), each at most `budget` lines,
   as {:cut-point :cut-end?} over their paths `paths`, longest-first."
  [forms paths budget]
  (let [lines (mapv (fn [loc] (let [{:keys [row end-row]} (meta (z/node loc))]
                                (if (and row end-row) (inc (- end-row row)) 1)))
                    forms)
        runs (reduce (fn [runs i]
                       (let [cur (peek runs)
                             size (reduce + (map lines cur))]
                         (if (and (seq cur) (<= (+ size (lines i)) budget))
                           (conj (pop runs) (conj cur i))
                           (conj runs [i]))))
                     [] (range (count forms)))]
    (->> runs
         (sort-by #(- (reduce + (map lines %))))
         (map (fn [run] (cond-> {:cut-point (nth paths (first run))}
                          (next run) (assoc :cut-end (peek (nth paths (peek run))))))))))

(defn- stage-call?
  "True when the body form `loc` calls one of the stage names in `taken`."
  [taken loc]
  (contains? taken (some-> (head-sym loc) name)))

(defn- flat-step
  "The cut of `source` that lifts its longest contiguous run of at most
   `budget` lines among the body forms that call no stage named in `taken`,
   or nil."
  [source budget taken]
  (let [root (:ok (single-form source))
        metrics (measure source)
        [arity] (some-> root defn-form/arities)]
    (when (and arity metrics)
      (let [body (->> (:body arity)
                      (partition-by #(stage-call? taken (:loc %)))
                      (remove #(stage-call? taken (:loc (first %))))
                      (sort-by #(- (count %)))
                      first)]
        (->> (run-cuts (mapv :loc body) (mapv :path body) budget)
             (remove #(whole-body? root %))
             (keep #(lowered source % taken))
             (filter #(better? metrics %))
             first)))))

(defmethod plan-cuts :flat
  [source thresholds]
  (let [limit (:body-loc thresholds)
        budget (max 2 (quot (* 3 limit) 4))]
    (greedy source
            (fn [src taken] (flat-step src budget taken))
            #(<= (:body-loc %) limit))))

;; =============================================================================
;; Boundary
;; =============================================================================

(defn- within?
  "True when `metrics` sits within `thresholds` on nesting and length."
  [metrics thresholds]
  (and (<= (:nesting-depth metrics) (:nesting-depth thresholds))
       (<= (:body-loc metrics) (:body-loc thresholds))))

(defn low-value?
  "True when a plan taking a defn from the `before` metrics to the `after`
   metrics neither brings it within `thresholds` on nesting and length nor
   removes `min-nesting-gain` nesting levels."
  [before after thresholds]
  (not (or (within? after thresholds)
           (<= min-nesting-gain (- (:nesting-depth before) (:nesting-depth after))))))

(defn plan
  "Result of the measured cut plan of the defn `source` within `thresholds`
   (default `complexity/default-thresholds`): {:shape :cuts :before :after
   :stages [{:stage-name :lifted-lines :nesting-depth :body-loc}]
   :lifted-lines :low-value?}. Errors `:source/unreadable`,
   `:source/not-one-form`, `:source/not-a-defn`, and
   `:cut-point/none-accepted` when no cut improves the defn."
  ([source] (plan source complexity/default-thresholds))
  ([source thresholds]
   (r/let-ok [_root (defn-form/defn-root source)
              before (complexity/metrics-of source)]
     (let [steps (plan-cuts source thresholds)
           after (:after (peek steps))]
       (if (empty? steps)
         (r/err :cut-point/none-accepted {:shape (body-shape source thresholds)})
         (r/ok {:shape (body-shape source thresholds)
                :cuts (mapv :cut steps)
                :before (select-keys before [:nesting-depth :body-loc])
                :after (select-keys after [:nesting-depth :body-loc])
                :stages (mapv (fn [{:keys [stage-name lifted-lines stage]}]
                                {:stage-name stage-name :lifted-lines lifted-lines
                                 :nesting-depth (:nesting-depth stage) :body-loc (:body-loc stage)})
                              steps)
                :lifted-lines (reduce + (map :lifted-lines steps))
                :low-value? (low-value? before after thresholds)}))))))

(def CutPlan
  "A measured cut plan."
  [:map
   [:shape :keyword]
   [:cuts [:vector [:map [:cut-point [:vector nat-int?]] [:cut-end {:optional true} nat-int?]]]]
   [:before [:map [:nesting-depth nat-int?] [:body-loc pos-int?]]]
   [:after [:map [:nesting-depth nat-int?] [:body-loc pos-int?]]]
   [:stages [:vector [:map [:stage-name :string] [:lifted-lines pos-int?]
                      [:nesting-depth nat-int?] [:body-loc pos-int?]]]]
   [:lifted-lines nat-int?]
   [:low-value? :boolean]])

(m/=> body-shape [:=> [:cat :string :map] [:enum :flat :nested]])
(m/=> plan [:function
            [:=> [:cat :string] [:or [:map [:ok CutPlan]] [:map [:error :qualified-keyword]]]]
            [:=> [:cat :string :map] [:or [:map [:ok CutPlan]] [:map [:error :qualified-keyword]]]]])
