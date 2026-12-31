;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.multi.pipeline
  "Pure orchestration of a carto batch: grammar -> validation -> strategy ->
   report. Speaks only to ports, holds no state, and knows nothing about the
   MCP wire - `handlers.multi-ops` owns that edge.

   `run` answers a Result: `{:ok BatchReport}` or `{:error {...}}`. Every
   REFUSAL of the batch as a whole is an error; a per-op failure is a row
   inside a successful report."
  (:require [clojure.string :as str]
            [hive-dsl.result :as r]
            [hive-carto.cartography.handlers.multi.deferred :as deferred]
            [hive-carto.cartography.handlers.multi.op :as op]
            [hive-carto.cartography.handlers.multi.ports :as ports]
            [hive-carto.cartography.handlers.multi.strategy :as strategy]
            [hive-carto.cartography.handlers.multi.project :as project]))

(declare usage)

;; =============================================================================
;; Validation — nothing runs until every op is admissible
;; =============================================================================

(defn- first-indexed
  [pred coll]
  (first (keep-indexed (fn [i x] (when (pred x) [i x])) coll)))

(defn validate
  "Normalize and gate every OpSpec BEFORE any of them runs.

   -> `{:ok [NormalizedOp ...]}` or an error Result carrying one of
   :multi/bad-op-spec, :multi/unknown-command, :multi/nested. Messages are
   caller-facing prose and are already prefixed."
  [dispatcher op-specs]
  (let [normalized (mapv op/normalize op-specs)]
    (if-let [[i bad] (first-indexed :error normalized)]
      (r/err :multi/bad-op-spec
             {:message (str "multi: ops[" i "]: " (:error bad)) :index i})
      (let [resolved (mapv #(assoc % :canonical (ports/canonical dispatcher (:command %)))
                           normalized)
            unknown  (first-indexed (comp nil? :canonical) resolved)
            nested   (first-indexed #(= "multi" (:canonical %)) resolved)]
        (cond
          unknown
          (r/err :multi/unknown-command
                 {:message (str "multi: ops[" (first unknown) "]: unknown command "
                                (pr-str (:command (second unknown)))
                                ". Command names are separator-insensitive; "
                                "run command=help for the listing.")
                  :index   (first unknown)})

          nested
          (r/err :multi/nested
                 {:message (str "multi: multi cannot nest. ops[" (first nested)
                                "] is itself a multi; flatten the batch instead.")
                  :index   (first nested)})

          :else
          (r/ok resolved))))))

(defn- parse
  "Read :ops off the batch params. -> Result<[OpSpec ...]>"
  [params]
  (let [parsed (op/parse-ops (:ops params))]
    (cond
      (:error parsed)
      (r/err :multi/bad-ops
             {:message (str "multi: " (:error parsed))
              :usage   (usage)})

      (> (count (:ops parsed)) op/max-ops)
      (r/err :multi/too-many-ops
             {:message (str "multi: " (count (:ops parsed)) " ops exceeds the cap of "
                            op/max-ops ". Split the batch.")
              :max-ops op/max-ops})

      :else
      (r/ok (:ops parsed)))))

;; =============================================================================
;; Report
;; =============================================================================

(defn- report
  "Fold an execution's rows into a BatchReport.

   Rows are projected here, not in the strategy: `:select` narrows what is
   REPORTED, never what a later op could compute from an earlier one."
  [{:keys [ops shared id refused elapsed-ms outcome]}]
  (let [results (mapv project/apply-select (:results outcome))
        failed  (count (remove :ok? results))]
    (cond-> {:command   "multi"
             :count     (count ops)
             :ok        (- (count results) failed)
             :failed    failed
             :ms        elapsed-ms
             :parallel? (and (= :parallel id) (nil? (:degraded outcome)))
             :strategy  id
             :results   results}
      (seq shared)          (assoc :shared (vec (sort (map name (keys shared)))))
      refused               (assoc :parallel-refused refused)
      (:degraded outcome)   (assoc :degraded (:degraded outcome))
      (:stopped-after outcome)
      (assoc :stopped-after (:stopped-after outcome)
             :not-run (- (count ops) (count results)))
      (pos? failed)
      (assoc :hint (str failed " of " (count ops) " ops failed; each row carries "
                        "its own :error under :result.")))))

;; =============================================================================
;; Entry
;; =============================================================================

(def ^:dynamic *execute*
  "Execution port, (fn [strategy dispatcher shared ops]) -> the strategy's
   outcome. The default runs a write batch with one post-write pass at its end
   (`multi.deferred/execute`); `ports/execute` runs every write's own pass.
   Holds the Var, so hot reload and test bindings reach every call."
  #'deferred/execute)

(defn run
  "Execute a carto batch through `dispatcher`.

   -> Result<BatchReport>. Every refusal of the batch AS A WHOLE is an error
   Result; a per-op failure is a row inside a successful report."
  [dispatcher params]
  (r/let-ok [op-specs (parse params)
             ops      (validate dispatcher op-specs)]
    (let [shared  (op/shared-defaults params)
          {:keys [strategy id refused]} (strategy/select params ops dispatcher)
          t0      (System/nanoTime)
          outcome (*execute* strategy dispatcher shared ops)]
      (r/ok (report {:ops        ops
                     :shared     shared
                     :id         id
                     :refused    refused
                     :elapsed-ms (long (/ (- (System/nanoTime) t0) 1000000))
                     :outcome    outcome})))))

(defn usage
  "One line naming what `multi` currently accepts, read off the live
   registries so it cannot drift from them."
  []
  (str "multi runs N carto commands in one call. Op spellings: "
       (str/join ", " (map name (op/registered-spellings)))
       ". :ops source text is read as: "
       (str/join ", " (map name (op/registered-decoders)))
       ". Strategies: " (str/join ", " (map name (strategy/registered))) "."))
