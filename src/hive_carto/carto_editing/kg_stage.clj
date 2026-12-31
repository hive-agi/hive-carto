;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)
(ns hive-carto.carto-editing.kg-stage
  "Wall time of each sub-stage of a KG pass (`scan/scan-files!` and the
   post-write pass around it), recorded as `[:carto/kg-stage stage]` through
   the same metrics sink as `write-stage`. The stage set is closed (`stages`).
   Recording never throws and never changes the value a stage returns.

   A pass accumulator (`pass`) sums the stages that run once per batch, so a
   pass records each stage it ran exactly ONCE when `flush!` closes it, with
   the summed time and :error when any run of it failed."
  (:require [hive-carto.carto-editing.write-stage :as write-stage]))

(def stages
  "The sub-stages a KG pass is timed in."
  #{:scan-files :analysis :source-sync :dependency-entries :register-grammars
    :discovery :collectors :snippet-resolve :embed :edge-write :reconcile
    :snippet-reconcile :clear-owed :settle-record :lock-wait :pool-wait})

(def ^:dynamic *record!*
  "Stage sink port, (fn [key nanos outcome]) where key is
   `[:carto/kg-stage stage]` and outcome is :ok or :error. Holds the Var,
   so hot reload and test bindings reach every call."
  #'write-stage/metrics-sink)

(defn record!
  "Record STAGE as having taken NANOS with OUTCOME. Never throws."
  [stage nanos outcome]
  (try (*record!* [:carto/kg-stage stage] nanos outcome)
       (catch Throwable _ nil))
  nil)

(defn pass
  "A fresh pass accumulator: an atom of {stage {:nanos n :outcome kw}}."
  []
  (atom {}))

(defn- merge-run [prior nanos outcome]
  {:nanos   (+ (long (:nanos prior 0)) (long nanos))
   :outcome (if (or (= :error (:outcome prior)) (= :error outcome)) :error :ok)})

(defn note!
  "Add one run of STAGE (NANOS, OUTCOME) to ACC, or record it at once when
   ACC is nil. Never throws."
  [acc stage nanos outcome]
  (if acc
    (try (swap! acc update stage merge-run nanos outcome)
         (catch Throwable _ nil))
    (record! stage nanos outcome))
  nil)

(defn flush!
  "Record every stage ACC holds once, then empty it. Never throws."
  [acc]
  (when acc
    (let [[runs _] (try (reset-vals! acc {}) (catch Throwable _ [{} nil]))]
      (doseq [[stage {:keys [nanos outcome]}] runs]
        (record! stage nanos outcome))))
  nil)

(defn timed*
  "Call THUNK and note its wall time under STAGE into ACC (nil records at
   once): :error when it throws (rethrown), else :ok. Returns the value."
  [acc stage thunk]
  (let [t0 (System/nanoTime)
        v  (try (thunk)
                (catch Throwable t
                  (note! acc stage (- (System/nanoTime) t0) :error)
                  (throw t)))]
    (note! acc stage (- (System/nanoTime) t0) :ok)
    v))

(defn with-pass*
  "Run (F acc) on a fresh pass accumulator, timed as STAGE, and flush the
   accumulator once when F returns or throws, so each stage the pass ran is
   recorded once. Returns F's value; a throw from F is rethrown."
  [stage f]
  (let [acc (pass)]
    (try (timed* acc stage #(f acc))
         (finally (flush! acc)))))
