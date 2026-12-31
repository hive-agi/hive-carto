;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.detectors.hotspot
  "Function-level hotspots: complexity x churn, with a refactor proposal.

   Joins two sibling detectors on :file. `:complexity` measures each defn
   over budget; `:churn` counts git commits per file. A form is a hotspot
   when it is both over budget AND its file changes often.

   score      = complexity ratio (worst overshoot as a multiple of the limit)
                x commits in the churn window
   confidence = complexity confidence x churn saturation (0.5 at 1 commit,
                1.0 from :hot-commits commits)

   Each row carries :proposal, a data map naming the carto command that
   starts the remediation for the row's worst dimension. The proposal is a
   pointer, never an applied edit.

   Test sources are skipped unless :include-tests is true."
  (:require [clojure.string :as str]
            [hive-carto.cartography.admission :as admission]
            [hive-carto.cartography.detectors.cache :as detect-cache]
            [hive-carto.cartography.detectors.core :as core]
            [hive-carto.cartography.detectors.complexity :as complexity]))

;; =============================================================================
;; Pure core
;; =============================================================================

(def default-hot-commits
  "Commit count at which churn saturation reaches 1.0."
  10)

(def proposals
  "Worst complexity dimension -> remediation pointer."
  {:nesting-depth {:refactor :extract-stage
                   :hint     "Lift the deepest branch into a named stage fn."}
   :cyclomatic    {:refactor :split-dispatch
                   :command  "carto recipe recipe=result-railway | carto formula smell=closed-dispatch"
                   :hint     "Collapse error ladders into a railway, or open a case ladder into a defmulti."}
   :body-loc      {:refactor :extract-helper
                   :command  "carto action_plan verb=pipeline-stage-vector | carto extract-helper"
                   :hint     "Cut the body into pipeline stages or shared helpers."}
   :arity         {:refactor :parameter-object
                   :command  "carto recipe recipe=parameter-object"
                   :hint     "Group the forwarded params into one map."}
   :rebinding     {:refactor :split-rebound-symbol
                   :hint     "Thread the repeated let binding."}})

(defn churn-saturation
  "0.5 at one commit, linear to 1.0 at `hot` commits. 0.0 at no commits."
  [commits hot]
  (if (pos? commits)
    (min 1.0 (+ 0.5 (* 0.5 (/ (double (dec commits))
                              (double (max 1 (dec hot)))))))
    0.0))

(defn join-hotspots
  "Pure: complexity rows x churn rows -> hotspot rows, unordered.

   Rows whose file has no churn are dropped. Test files are dropped unless
   :include-tests. Options: :include-tests, :hot-commits."
  [complexity-rows churn-rows {:keys [include-tests hot-commits]}]
  (let [hot          (or hot-commits default-hot-commits)
        file->churn  (into {} (map (juxt :file :churn)) churn-rows)]
    (into []
          (keep
           (fn [{:keys [qn file worst confidence] :as row}]
             (let [commits (long (get file->churn file 0))
                   ratio   (double (or (:score row)
                                       (/ (double (or (:overshoot row) 100)) 100.0)))]
               (when (and (pos? commits)
                          (or include-tests (not (core/test-source? file))))
                 {:qn         qn
                  :file       file
                  :line       (:line row)
                  :score      (* ratio commits)
                  :confidence (* (double confidence)
                                 (churn-saturation commits hot))
                  :churn      commits
                  :ratio      ratio
                  :worst      worst
                  :dimensions (:dimensions row)
                  :metrics    (:metrics row)
                  :proposal   (merge (get proposals worst) (complexity/formula-proposal row))
                  :reason     (format "%s: %.1fx over budget on %s, file touched by %d commits."
                                      qn ratio (some-> worst name) commits)}))))
          complexity-rows)))

;; =============================================================================
;; Boundary
;; =============================================================================

(defn- sibling-rows
  "Rows of sibling detector `k` through the detector cache."
  [k params]
  (admission/check-cancelled!)
  (:ok (detect-cache/run-detector-cached k params) []))

(defn- ->long [v]
  (cond (number? v) (long v)
        (string? v) (parse-long (str/trim v))
        :else       nil))

(defn run-fn
  "Detector entry-point. Params: :scope (required), :include-tests,
   :hot-commits, the :complexity thresholds (:max-cyclomatic :max-nesting
   :max-arity :max-body-loc :max-rebinding) and the :churn window
   (:since-days :repo-root :paths), which pass through to the siblings."
  [{:keys [scope include-tests hot-commits since-days repo-root paths
           max-cyclomatic max-nesting max-arity max-body-loc max-rebinding]}]
  (let [scope' (when (string? scope) (not-empty (str/trim scope)))]
    (if-not scope'
      []
      (let [cx-params    (cond-> {:scope scope'}
                           max-cyclomatic (assoc :max-cyclomatic max-cyclomatic)
                           max-nesting    (assoc :max-nesting max-nesting)
                           max-arity      (assoc :max-arity max-arity)
                           max-body-loc   (assoc :max-body-loc max-body-loc)
                           max-rebinding  (assoc :max-rebinding max-rebinding))
            churn-params (cond-> {:scope scope'}
                           (->long since-days) (assoc :since-days (->long since-days))
                           repo-root           (assoc :repo-root repo-root)
                           paths               (assoc :paths paths))]
        (join-hotspots (sibling-rows :complexity cx-params)
                       (sibling-rows :churn churn-params)
                       {:include-tests (true? include-tests)
                        :hot-commits   (->long hot-commits)})))))

;; =============================================================================
;; Registration
;; =============================================================================

(core/register!
 :hotspot
 {:name        "hotspot"
  :description (str "Function-level hotspots: defns over the complexity budget "
                    "in files with git churn. score = complexity ratio x commits. "
                    "Each row carries :proposal, the carto command that starts the "
                    "remediation for its worst dimension. Tests skipped unless "
                    ":include-tests.")
  :run-fn      #'run-fn
  :rank-by     :score
  :footprint   {:ns-pattern-honored? false
                :form-types          #{"defn" "defn-"}
                :relations           #{}
                :params-keys         #{:scope :include-tests :hot-commits
                                       :since-days :repo-root :paths
                                       :max-cyclomatic :max-nesting :max-arity
                                       :max-body-loc :max-rebinding}}})
