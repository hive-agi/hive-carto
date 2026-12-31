;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.multi.deferred
  "One post-write pass per run of writes in a batch. Every write's post-write
   pass is deferred (`post-write/with-deferred-passes`); each op still lands
   and journals on its own. ONE pass over the union of the files a run of
   writes touched runs before the next op of another command (unless that op
   plans from disk only, `index-free?`: a text write, a text refactor-tx) and
   at batch end, and every deferred row is re-projected with that pass's verdict for
   its file. The batch answers only after its last pass settles or its budget
   expires; a failed pass degrades rows, it never un-lands a write."
  (:require [hive-carto.carto-editing.edit-outcome :as outcome]
            [hive-carto.carto-editing.post-write :as post-write]
            [hive-carto.cartography.handlers.multi.ports :as ports]
            [hive-carto.cartography.handlers.text-tx :as text-tx]
            [malli.core :as m]))

(def ^:private projected-keys
  "Answer fields `edit-outcome/project` owns; replaced wholesale on re-projection."
  [:ok? :applied? :reindexed? :reindex-pending :reindex-reason :reindex-error
   :index-evidence :next :write-outcome :reason])

(defn- deferred-tx-row?
  "True when ROW is a landed text transaction (refactor-tx of text ops) whose
   one commit pass was deferred to the batch: its :index carries the
   deferred reason."
  [row]
  (= post-write/deferred-reason (get-in row [:result :index :reason])))

(defn deferred-row?
  "True when ROW's result is a landed write whose pass was deferred to the
   batch: a single-file write, or a text transaction (`deferred-tx-row?`)."
  [row]
  (or (= post-write/deferred-reason (get-in row [:result :reindex-reason]))
      (deferred-tx-row? row)))

(defn- no-outcome
  "The outcome of a deferred file the batch pass did not report."
  []
  {:reindex :error :reason "the batch pass did not report this file"})

(defn- settle-tx-row
  "A deferred text-transaction ROW with its :index replaced by the batch
   pass's verdict over its :files-changed (`edit-outcome/summarize`), the
   per-file outcomes under :index :files."
  [outcomes row]
  (let [per-file (into {} (map (fn [f] [f (get outcomes (post-write/canonical-path f) (no-outcome))]))
                       (get-in row [:result :files-changed]))]
    (update row :result assoc
            :index (assoc (outcome/summarize per-file) :files per-file)
            :batch-pass true)))

(defn settle-row
  "ROW re-projected with OUTCOMES, {canonical-file ReindexOutcome}. A deferred
   row whose file has no outcome answers :error, never :indexed. Any other row
   is returned unchanged."
  [outcomes row]
  (cond
    (deferred-tx-row? row) (settle-tx-row outcomes row)
    (not (deferred-row? row)) row
    :else
    (let [{:keys [file scope commit-id] :as result} (:result row)
          index    (get outcomes (post-write/canonical-path file) (no-outcome))
          projected (outcome/project {:file      file
                                      :scope     scope
                                      :commit-id (some-> commit-id str)
                                      :write     {:write :applied}
                                      :index     index})]
      (assoc row :result (merge (apply dissoc result projected-keys)
                                projected
                                {:batch-pass true})))))

(def ^:private disk-planned-commands
  "Write commands that plan from the bytes on disk and never read the index,
   so a pass still deferred cannot change what they do."
  #{"raw-splice" "find-replace"})

(defn index-free?
  "True when the op PARAMS (canonical COMMAND) plans from disk only, so the
   batch need not flush the passes deferred so far before it: a raw-splice
   or find-replace, or a refactor-tx whose ops are all text ops
   (`text-tx/text-op?`)."
  [command params]
  (let [ops (:ops params)]
    (boolean
     (or (contains? disk-planned-commands command)
         (and (= "refactor-tx" command)
              (sequential? ops)
              (seq ops)
              (every? #(and (map? %) (text-tx/text-op? %)) ops))))))

(m/=> index-free? [:=> [:cat [:maybe :string] [:maybe :map]] :boolean])

(defrecord DeferringDispatcher [inner flush! batch deferring]
  ports/ICommandDispatcher
  (dispatch [_ params]
    ;; `deferring` is keyed by [command index-free?]: a text refactor-tx that
    ;; deferred its pass never lets a STRUCTURAL refactor-tx (which reads the
    ;; KG) skip the flush.
    (let [command (:command params)
          free?   (index-free? (ports/canonical inner command) params)
          k       [command free?]]
      (when-not (or free? (contains? @deferring k))
        (flush!))
      (let [before (post-write/deferred-count batch)
            resp   (ports/dispatch inner params)]
        (when (> (post-write/deferred-count batch) before)
          (swap! deferring conj k))
        resp)))
  (canonical [_ command] (ports/canonical inner command))
  (mutating? [_ command] (ports/mutating? inner command)))

(defn deferring-dispatcher
  "INNER wrapped so the passes it defers stay ordered against every other op:
   before an op whose command has not deferred a pass in this batch, every
   pass deferred so far is flushed, so a read after a write reads its result.
   Ops of a command already seen deferring keep accumulating."
  [inner flush!]
  (->DeferringDispatcher inner flush! post-write/*batch* (atom #{})))

(def ^:dynamic *batch-ms*
  "The batch's own time bound in ms, nil for none: read at call time from the
   params' :timeout-ms (or :timeout seconds), else the 120 s carto default."
  nil)

(def default-batch-ms
  "The carto call bound a batch with no timeout of its own runs under."
  120000)

(defn batch-ms
  "The ms bound of the batch PARAMS describe: `*batch-ms*` when bound, else
   :timeout-ms, else :timeout in seconds, else `default-batch-ms`; 0 is none."
  [params]
  (let [ms (or *batch-ms*
               (some-> (:timeout-ms params) str parse-long)
               (some-> (:timeout params) str parse-double (* 1000) long)
               default-batch-ms)]
    (when (pos? ms) ms)))

(defn execute
  "Execute OPS with STRATEGY, every post-write pass deferred and run once per
   run of writes (`deferring-dispatcher`), the last before this returns, and
   none awaited past the batch's deadline (`post-write/*batch-deadline-ms*`,
   from SHARED's bound by `batch-ms`). Rows whose pass was deferred are
   settled from it, a pass that did not finish in time answering its rows as
   pending, row by row. -> the strategy's outcome, rows settled."
  [strategy dispatcher shared ops]
  (let [ms (batch-ms shared)
        {:keys [value outcomes]}
        (binding [post-write/*batch-deadline-ms*
                  (or post-write/*batch-deadline-ms*
                      (when ms (+ (System/currentTimeMillis) ms)))]
          (post-write/with-deferred-passes
            (fn [flush!]
              (ports/execute strategy (deferring-dispatcher dispatcher flush!) shared ops))))]
    (update value :results #(mapv (partial settle-row outcomes) %))))

