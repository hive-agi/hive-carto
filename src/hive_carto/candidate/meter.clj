;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.candidate.meter
  "Materialization metering: how often the disposable overlay was actually
   made and unmade.

   Two independent readings. An ATTEMPT is one `run-overlay` call. A
   MATERIALIZATION is a call that reached the tree: exactly those whose result
   carries an `:overlay/receipt`. The two pre-flight refusals
   (`:overlay/empty-patch`, `:overlay/unresolvable-targets`) carry no receipt
   and are attempts only; a partial apply that was rolled back carries one and
   is a materialization. A call that throws before returning is counted as a
   materialization, because an unknown cycle may not be reported as none.

   A reading is `:measured` with a count or `:abstain` with a reason. An
   unwired meter abstains, and an abstention is never proof: only a MEASURED
   zero satisfies `ZeroMaterializations`, and `require-meter` refuses a port
   set that carries no meter."
  (:require [hive-carto.candidate.overlay :as overlay]
            [hive-dsl.result :as r]
            [malli.core :as m]))

;;; ---------------------------------------------------------------------------
;;; L0 — the reading
;;; ---------------------------------------------------------------------------

(def MeasuredReading
  "The :measured branch of `MeterReading`: a non-negative count. Closed, so no
   abstention reason rides along."
  [:map {:closed true}
   [:meter/status [:= :measured]]
   [:meter/value nat-int?]])

(def AbstainingReading
  "The :abstain branch of `MeterReading`: a reason and no count slot at all, so
   an abstention can never be read as zero."
  [:map {:closed true}
   [:meter/status [:= :abstain]]
   [:meter/reason :keyword]])

(def MeterReading
  "One metering reading: `MeasuredReading` or `AbstainingReading`, tagged by
   `:meter/status`. The two branches share no key but the tag."
  [:multi {:dispatch :meter/status}
   [:measured MeasuredReading]
   [:abstain AbstainingReading]])

(def ZeroMaterializations
  "The reading a stage that must not materialize is required to carry: a
   MEASURED zero. Neither a non-zero count nor an abstention is
   representable, so an unmetered stage cannot report this at all."
  [:map {:closed true}
   [:meter/status [:= :measured]]
   [:meter/value [:= 0]]])

(def ^:private reading-valid? (m/validator MeterReading))
(def ^:private zero-valid? (m/validator ZeroMaterializations))

(def unwired
  "The reading of a meter that was never wired."
  {:meter/status :abstain :meter/reason :meter/unwired})

(defn measured
  [n]
  {:meter/status :measured :meter/value (long n)})

(defn abstaining
  [reason]
  {:meter/status :abstain :meter/reason reason})

(defn reading?
  [x]
  (reading-valid? x))

(defn measured-zero?
  "True only of a reading that MEASURED zero."
  [x]
  (zero-valid? x))

(defn measured-count
  "The count of a measured reading, or nil when the reading abstains."
  [x]
  (when (= :measured (:meter/status x))
    (:meter/value x)))

(defn delta
  "The count between two readings. Measured only when BOTH readings were
   measured; otherwise the span was not observed and says so."
  [before after]
  (let [b (measured-count before)
        a (measured-count after)]
    (if (and b a)
      (measured (max 0 (- a b)))
      unwired)))

;;; ---------------------------------------------------------------------------
;;; L1 — the meter port
;;; ---------------------------------------------------------------------------

(defprotocol IMaterializationMeter
  (record-attempt! [meter]
    "Record one overlay call, whether or not it reached the tree.")
  (record-materialization! [meter]
    "Record one materialize/restore cycle.")
  (meter-reading [meter]
    "Return this meter's MATERIALIZATION reading.")
  (attempt-reading [meter]
    "Return this meter's ATTEMPT reading."))

(defrecord AtomMeter [materializations attempts]
  IMaterializationMeter
  (record-attempt! [_] (swap! attempts inc) nil)
  (record-materialization! [_] (swap! materializations inc) nil)
  (meter-reading [_] (measured @materializations))
  (attempt-reading [_] (measured @attempts)))

(defn atom-meter
  "A meter counting into its own atoms. The only supported constructor."
  []
  (->AtomMeter (atom 0) (atom 0)))

(defn meter?
  [x]
  (and (some? x) (satisfies? IMaterializationMeter x)))

(defn reading
  "Total reader for MATERIALIZATIONS: any value that is not a meter reads as
   an explicit abstention, never as zero. For reporting only — an abstention
   read here is not admissible where a measured zero is required."
  [meter]
  (if (meter? meter)
    (r/rescue unwired (meter-reading meter))
    unwired))

(defn attempts
  "Total reader for ATTEMPTS, with the same abstention discipline as
   `reading`."
  [meter]
  (if (meter? meter)
    (r/rescue unwired (attempt-reading meter))
    unwired))

(defn require-meter
  "Refuse a missing or non-conforming meter instead of degrading to an
   abstention. A declared zero-materialization invariant cannot be carried by
   an unwired meter."
  [meter]
  (if (meter? meter)
    (r/ok meter)
    (r/err :meter/unwired {:meter meter})))

;;; ---------------------------------------------------------------------------
;;; L2 — the overlay decorator
;;; ---------------------------------------------------------------------------

(defn- materialized-cycle?
  "True when `result` reports that the overlay reached the tree. The receipt
   sits at the top level on the refusal paths and inside `:ok` on the success
   path; the pre-flight refusals carry none."
  [result]
  (boolean (or (:overlay/receipt result)
               (:overlay/receipt (:ok result)))))

(defrecord MeteredOverlay [inner meter]
  overlay/ICandidateOverlay
  (run-overlay [_ request body-fn]
    (record-attempt! meter)
    (let [result (try
                   (overlay/run-overlay inner request body-fn)
                   (catch Throwable t
                     (record-materialization! meter)
                     (throw t)))]
      (when (materialized-cycle? result)
        (record-materialization! meter))
      result))) 

 (defn metered-overlay?
  "True when x is a materialization-metering overlay decorator."
  [x]
  (instance? MeteredOverlay x))

(defn metered-overlay
  "Decorate `inner` so every materialize/restore cycle is counted. Counting at
   `run-overlay` means an observation served from the patch-digest cache is
   correctly NOT counted; counting on the receipt means a refusal that never
   touched the tree is counted as an attempt only."
  [inner meter]
  (cond
    (not (satisfies? overlay/ICandidateOverlay inner))
    (r/err :meter/invalid-overlay {:overlay inner})

    (not (meter? meter))
    (r/err :meter/invalid-meter {:meter meter})

    :else
    (r/ok (->MeteredOverlay inner meter))))
