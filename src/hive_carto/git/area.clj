;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.git.area
  "Boundary facade for enriching plain git AreaDiff values with carto forms.
   No dependency on hive-git or hive-schemas at runtime."
  (:require [hive-carto.cartography.scope :as scope]
            [hive-carto.git.area.domain :as domain]
            [hive-carto.git.area.port :as port]
            [hive-carto.git.area.store :as store]
            [hive-dsl.result :as r]
            [hive-carto.cartography.scan.tier :as tier]
            [hive-carto.cartography.lang.tier :as lang]))

(defn- absolute-change-path [repo path]
  (let [root (.normalize (.toAbsolutePath (.toPath (java.io.File. ^String repo))))
        relative (.toPath (java.io.File. ^String path))
        target (.normalize (.resolve root relative))]
    (when-not (and (not (.isAbsolute relative))
                   (.startsWith target root))
      (throw (ex-info "Change path is outside checkout" {:path path :repo repo})))
    (str target)))

(defn- measure-change [reader scope repo change]
  (if (or (= :deleted (:change/status change))
          (not (seq (:change/hunks change))))
    (r/ok (domain/annotate-change [] change))
    (r/let-ok [spans (port/spans-of reader scope
                                    (absolute-change-path repo (:change/path change)))]
      (if (and (vector? spans)
               (every? (fn [{:keys [qn start end]}]
                         (and (string? qn) (seq qn)
                              (integer? start) (pos? start)
                              (integer? end) (>= end start)))
                       spans))
        (r/ok (domain/annotate-change spans change))
        (r/err :git-area/invalid-spans)))))

(def ^:private unmeasured-reason
  "Why one change could not be measured, by the error its measurement raised.
   A new failure kind is a new entry here; anything unlisted reads as the
   store being unavailable."
  {:git-area/invalid-path  :invalid-path
   :git-area/invalid-spans :invalid-spans})

(defn- indexed-language?
  "Whether carto indexes files like `path` at all (its own tier registry)."
  [path]
  (boolean (or (tier/clojure-tier-file? path) (lang/tier-for-path path))))

(defn- unmeasured [change reason]
  (assoc change :change/forms-unmeasured true :change/forms-reason reason))

(defn- measure-one
  "One change annotated, or marked unmeasured with a reason. A failure here
   never touches the other changes of the diff."
  [reader scope repo change]
  (if (and (not= :deleted (:change/status change))
           (seq (:change/hunks change))
           (not (indexed-language? (:change/path change))))
    (unmeasured change :not-indexed-language)
    (let [attempt (r/try-effect* :git-area/invalid-path
                    (measure-change reader scope repo change))
          result  (if (r/ok? attempt) (:ok attempt) attempt)]
      (if (r/ok? result)
        (:ok result)
        (unmeasured change (get unmeasured-reason (:error result) :spans-unavailable))))))

(defn- measure [reader area-diff]
  (r/let-ok [sc (scope/canonical (:diff/repo area-diff))]
    (if (-> sc meta :scope/unresolved)
      (r/err :git-area/scope-unresolved)
      (r/ok (update area-diff :diff/changes
                    (fn [changes]
                      (mapv #(measure-one reader sc (:diff/repo area-diff) %) changes)))))))

(defn annotate-with
  "Enrich AreaDiff using an IFormSpans implementation. Failure preserves the
   original changes and marks :diff/forms-unmeasured true, never inventing an
   empty :hunk/forms. Useful for testing the complete boundary with a stub."
  [reader area-diff]
  (let [result (r/try-effect* :git-area/annotation-failed
                 (if (domain/valid-area-diff? area-diff)
                   (measure reader area-diff)
                   (r/err :git-area/invalid-area-diff)))]
    (if (and (r/ok? result) (r/ok? (:ok result)))
      (:ok (:ok result))
      (if (map? area-diff)
        (assoc area-diff :diff/forms-unmeasured true)
        area-diff))))

(defn annotate
  "Annotate git's plain AreaDiff with qualified forms. Only public cross-repo
   entry point: (fn [area-diff] -> area-diff). Missing index, scope or store
   preserves the diff and marks it unmeasured."
  [area-diff]
  (annotate-with (store/->carto-form-spans) area-diff))
