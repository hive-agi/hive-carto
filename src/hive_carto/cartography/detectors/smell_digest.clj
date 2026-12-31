;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.detectors.smell-digest
  "Per-file smell digest: joins the smell detectors' rows on :file and ranks
   the carto commands that remediate them.

   One row per file:
     :qn         <ns>/__file__
     :counts     {smell n}
     :strongest  {smell {:qn :line :confidence :reason}}
     :proposals  [{:smell :qn :line :command :hint} ...], strongest first
     :score      sum over findings of smell weight x finding confidence
     :confidence strongest finding confidence

   A :struct-dup cluster counts once in every file holding a member.
   Test sources are skipped unless :include-tests is true."
  (:require [clojure.string :as str]
            [hive-carto.cartography.detectors.cache :as detect-cache]
            [hive-carto.cartography.detectors.core :as core]))

;; =============================================================================
;; Pure core
;; =============================================================================

(def smell-weights
  "Smell -> weight of one finding in a file's :score."
  {:hotspot     3.0
   :struct-dup  2.0
   :case-ladder 2.0
   :move-cand   1.5
   :inline-cand 1.0
   :dead-code   1.0
   :api-bloat   0.5})

(def smells
  "Sibling detectors the digest joins, heaviest first."
  [:hotspot :struct-dup :case-ladder :move-cand :inline-cand :dead-code :api-bloat])

(defn- proposal-for
  "{:command :hint} naming the carto command that remediates finding `row`."
  [smell {:keys [qn caller-qn suggested-target-ns duplicates proposal]}]
  (case smell
    :hotspot     {:command (or (:command proposal) "carto action_plan verb=extract-stage")
                  :hint    (or (:hint proposal) "Split the form along its worst dimension.")}
    :inline-cand {:command (str "carto action_plan verb=inline-form qn=" qn)
                  :hint    (str "Fold into its sole caller " caller-qn ".")}
    :move-cand   {:command (str "carto carto_move_forms qns=[" qn "] target-ns="
                                suggested-target-ns)
                  :hint    (str "Every outside caller lives in " suggested-target-ns ".")}
    :struct-dup  {:command "carto extract-helper"
                  :hint    (str "Same shape as " (str/join ", " (take 3 duplicates))
                                (when (< 3 (count duplicates))
                                  (str ", +" (- (count duplicates) 3) " more"))
                                "; share one helper.")}
    :case-ladder {:command "carto formula smell=closed-dispatch"
                  :hint    "Open the kind-case ladder into a defmulti."}
    :dead-code   {:command (str "carto carto_refs qn=" qn " then carto delete-form qn=" qn)
                  :hint    "No entry point reaches it; confirm no refs, then delete."}
    :api-bloat   {:command (str "carto write-form qn=" qn " (defn -> defn-)")
                  :hint    "Only its own namespace calls it; make it private."}))

(defn- struct-dup-findings
  "One finding per cluster member, each anchored in the member's own file."
  [{:keys [duplicate-rows qn duplicates] :as row}]
  (let [members (or (seq duplicate-rows) [(select-keys row [:qn :file :line])])
        all-qns (into [qn] duplicates)]
    (for [m members]
      (merge row m {:duplicates (vec (remove #{(:qn m)} all-qns))}))))

(defn- findings
  "Flat seq of {:smell :row} over `rows-by-smell`, struct-dup clusters
   expanded per member."
  [rows-by-smell]
  (for [smell smells
        row   (get rows-by-smell smell)
        row'  (if (= :struct-dup smell) (struct-dup-findings row) [row])]
    {:smell smell :row row'}))

(defn- strength
  [{:keys [smell row]}]
  (* (get smell-weights smell 1.0) (double (or (:confidence row) 0.0))))

(defn- finding-order
  [f]
  [(- (strength f)) (- (double (or (:score (:row f)) 0.0))) (str (:qn (:row f)))])

(defn- ns-of [qn]
  (when-let [i (and (string? qn) (str/last-index-of qn "/"))]
    (subs qn 0 i)))

(defn- file-row
  [file fs]
  (let [ordered   (sort-by finding-order fs)
        counts    (into (sorted-map) (frequencies (map :smell fs)))
        strongest (reduce (fn [m {:keys [smell row]}]
                            (if (contains? m smell)
                              m
                              (assoc m smell (select-keys row [:qn :line :confidence :reason]))))
                          {} ordered)
        ns-name   (or (some (comp ns-of :qn :row) ordered) file)]
    {:qn         (str ns-name "/__file__")
     :file       file
     :line       1
     :score      (reduce + 0.0 (map strength fs))
     :confidence (reduce max 0.0 (map #(double (or (:confidence (:row %)) 0.0)) fs))
     :counts     counts
     :strongest  strongest
     :proposals  (mapv (fn [{:keys [smell row]}]
                         (merge {:smell smell :qn (:qn row) :line (:line row)}
                                (proposal-for smell row)))
                       ordered)
     :reason     (format "%s: %d findings across %d smells (%s)."
                         ns-name (count fs) (count counts)
                         (str/join ", " (map (fn [[s n]] (str (name s) " " n)) counts)))}))

(defn digest
  "Pure: {smell rows} -> one digest row per file, unordered.
   Rows without a :file are dropped. Options: :include-tests."
  [rows-by-smell {:keys [include-tests]}]
  (->> (findings rows-by-smell)
       (filter (fn [{:keys [row]}]
                 (let [file (:file row)]
                   (and (string? file)
                        (or include-tests (not (core/test-source? file)))))))
       (group-by (comp :file :row))
       (mapv (fn [[file fs]] (file-row file fs)))))

;; =============================================================================
;; Boundary
;; =============================================================================

(defn- sibling-rows
  "Rows of sibling detector `k` through the detector cache."
  [k params]
  (:ok (detect-cache/run-detector-cached k params) []))

(defn run-fn
  "Detector entry-point. Params: :scope (required), :include-tests."
  [{:keys [scope include-tests]}]
  (let [scope' (when (string? scope) (not-empty (str/trim scope)))]
    (if-not scope'
      []
      (digest (into {} (map (fn [k] [k (sibling-rows k {:scope scope'})])) smells)
              {:include-tests (true? include-tests)}))))

;; =============================================================================
;; Registration
;; =============================================================================

(core/register!
 :smell-digest
 {:name        "smell-digest"
  :description (str "One row per file joining hotspot, struct-dup, case-ladder, "
                    "move-cand, inline-cand, dead-code and api-bloat findings: "
                    "counts per smell, the strongest finding per smell, and "
                    ":proposals naming the carto command that fixes each, "
                    "strongest first. score = weighted sum of finding "
                    "confidences. Tests skipped unless :include-tests.")
  :run-fn      #'run-fn
  :footprint   {:ns-pattern-honored? false
                :form-types          #{"defn" "defn-" "def"}
                :relations           #{:depends-on}
                :params-keys         #{:scope :include-tests}}})
