;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)
(ns hive-carto.carto-editing.write-stage
  "Wall time of each stage of a landed carto write, recorded as
   `[:carto/write-stage stage]` through the metrics port that also records
   `[:carto/query ...]` rows. The stage set is closed (`stages`); recording
   never throws and never changes the value a stage returns.")

(def stages
  "The stages a write is timed in. There is no :settle stage: a pass's
   settle is timed as the KG stage :settle-record (`kg-stage/stages`), under
   the :journal gate, so a write stage of the same name would only duplicate
   it."
  #{:verdict :lock :snapshot :write :journal :reindex :kg-pass
    :post-write :batch-pass :dispatch :decode})

(defonce ^:private metrics-record
  (let [d (delay (try (requiring-resolve 'hive-ttracking.metrics/record!)
                      (catch Throwable _ nil)))]
    (reify clojure.lang.IDeref
      (deref [_] (or @d (resolve 'hive-ttracking.metrics/record!))))))

(defn metrics-sink
  "The default sink: (fn [key nanos outcome]) into hive-ttracking's
   `metrics/record!` when that namespace is loaded, else a no-op."
  [k nanos outcome]
  (when-let [f @metrics-record]
    (f k nanos outcome)))

(def ^:dynamic *record!*
  "Stage sink port, (fn [key nanos outcome]) where key is
   `[:carto/write-stage stage]` and outcome is :ok or :error. Holds the Var,
   so hot reload and test bindings reach every call."
  #'metrics-sink)

(defn record!
  "Record STAGE as having taken NANOS with OUTCOME. Never throws."
  [stage nanos outcome]
  (try (*record!* [:carto/write-stage stage] nanos outcome)
       (catch Throwable _ nil))
  nil)

(defn timed*
  "Call THUNK and record its wall time under STAGE: :error when it throws
   (rethrown), else (OUTCOME-OF value), :ok by default. Returns the thunk's
   value."
  ([stage thunk] (timed* stage (constantly :ok) thunk))
  ([stage outcome-of thunk]
   (let [t0 (System/nanoTime)
         v  (try (thunk)
                 (catch Throwable t
                   (record! stage (- (System/nanoTime) t0) :error)
                   (throw t)))]
     (record! stage (- (System/nanoTime) t0)
              (try (or (outcome-of v) :ok) (catch Throwable _ :error)))
     v)))

(defn result-outcome
  "The outcome of a Result value: :error for an error Result, else :ok."
  [v]
  (if (and (map? v) (contains? v :error) (not (contains? v :ok))) :error :ok))

(defmacro timed
  "Evaluate BODY, recording its wall time under STAGE (see `timed*`)."
  [stage & body]
  `(timed* ~stage (fn [] ~@body)))

(defmacro timed-result
  "Evaluate BODY, a Result, recording its wall time under STAGE with the
   Result's own outcome (`result-outcome`)."
  [stage & body]
  `(timed* ~stage result-outcome (fn [] ~@body)))
