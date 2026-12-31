;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.foreign-op-facts
  "Pure payloads for the `:carto/operation-*` facts of a foreign-tier
   transaction (Go, Rust: any tier behind `ILangCheck`).

   `intent-payload` describes what a plan will touch; `closing-facts` turns the
   report `commit!` answered into the terminal facts, built by
   `operation-events/terminal-facts` and then enriched with the forms touched,
   the gate-by-gate verification and the iso edge counts. No effects: delivery
   is `operation-events/emit!`, called by the boundary."
  (:require [hive-carto.carto-editing.file-diff :as file-diff]
            [hive-carto.carto-editing.operation-events :as ops]
            [hive-dsl.result :as r]))

(defn intent-payload
  "Payload of the planned and started facts: the `:paths` a plan writes, the
   `:forms` (every op qn) and one `{:op :qn :file :replaced-lines}` per op.
   PLAN is a TxPlan (`:files` {path content}, `:ops`); FORMS overrides the
   qn list for transactions whose ops carry none (a rename)."
  [plan forms]
  (let [op-rows (mapv #(select-keys % [:op :qn :file :replaced-lines]) (:ops plan))]
    {:paths (vec (sort (keys (:files plan))))
     :forms (vec (or (seq forms)
                     (distinct (keep :qn op-rows))))
     :ops op-rows}))

(defn- run-check
  [run]
  {:id (str (or (:gate run) "check"))
   :status (if (:ok run) :passed :failed)})

(defn- check-rows
  [report]
  (let [check (:check report)]
    (cond
      (:skipped check)        [{:id "check" :status :skipped}]
      (seq (:runs check))     (mapv run-check (:runs check))
      (some? check)           [{:id "check" :status (if (false? (:ok check)) :failed :passed)}]
      (= :check (:gate report)) [{:id "check" :status :failed}]
      :else                   [])))

(defn- iso-rows
  [report]
  (let [iso (:iso report)]
    (cond
      (:skipped iso)         [{:id "iso" :status :skipped}]
      (some? iso)            [{:id "iso" :status :passed}]
      (= :iso (:gate report)) [{:id "iso" :status :failed}]
      :else                  [])))

(defn verification
  "One check per gate that ran, from a `commit!` REPORT: the tier's module
   gate runs (one per `:runs` entry) and the iso diff. A write that failed
   before any gate reports a single failed `transaction` check."
  [report]
  (let [checks (into (check-rows report) (iso-rows report))
        statuses (set (map :status checks))]
    {:status (cond
               (contains? statuses :failed) :failed
               (contains? statuses :passed) :passed
               (and (empty? checks) (false? (:ok? report))) :failed
               :else :not-run)
     :checks (if (and (empty? checks) (false? (:ok? report)))
               [{:id "transaction" :status :failed}]
               checks)}))

(defn- result-of
  "The `terminal-facts` input for REPORT: ok data carrying the diff against
   the PRE-IMAGES, or an error whose kind says whether files were restored."
  [report plan originals]
  (if (:ok? report)
    (r/ok (merge {:files-changed (:files-changed report)
                  :ops-executed (count (:ops plan))}
                 (file-diff/transaction-diff originals #(get (:files plan) %))))
    (r/err (if (:rolled-back? report) :rollback :write-failed)
           {:rollback-ok? (boolean (:rolled-back? report))})))

(defn closing-facts
  "Terminal facts closing the transaction described by CONTEXT.

   REPORT is what the boundary's `commit!` answered, PLAN the TxPlan it wrote,
   ORIGINALS the {path content} pre-images, INTENT the `intent-payload`.
   A success yields one completed fact carrying the unified `:diff`,
   `:file-deltas`, `:forms`, `:verification` and the `:iso` edge counts. A
   rolled-back failure yields failed then rolled-back; nothing stays on disk
   then, so no diff is carried."
  [context {:keys [report plan originals intent]}]
  (let [verified (verification report)]
    (mapv (fn [[event-id payload]]
            [event-id
             (cond-> (merge payload (select-keys intent [:paths :forms]))
               (= ops/completed-event event-id)
               (assoc :verification verified
                      :iso (:iso report)
                      :ops (:ops intent))

               (= ops/failed-event event-id)
               (assoc :verification verified
                      :gate (:gate report)
                      :message (:error report)))])
          (ops/terminal-facts context (result-of report plan originals)))))
