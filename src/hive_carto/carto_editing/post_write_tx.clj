;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)
(ns hive-carto.carto-editing.post-write-tx
  "The post-write pass of ONE journaled commit that touched N files: every
   file indexed, then ONE KG re-projection over all of them, under all their
   projection locks. A refactor-tx of text ops lands here; `post-write`'s
   `await-pass!` stays the single-file pass of a lone raw splice.

   It uses `post-write`'s ports (`*reindex-file!*`, `*reproject-kg!*`,
   `*post-write-tasks*`, `*reindex-timeout-ms*`), so every binding a test or
   hot reload installs there reaches this pass too.

   Inside an open batch of deferred passes (a `multi`), the commit joins
   that batch through `post-write/defer-files!` and the batch's ONE pass
   covers its files; with no batch, or a closed one, the pass runs here.

   The commit's owed :commit/reproject-scope is cleared only when the one
   re-projection succeeded (`edit-outcome/post-write-verdict`), the rule
   every other post-write pass keeps."
  (:require [hive-dsl.result :as r]
            [hive-carto.carto-editing.edit-outcome :as outcome]
            [hive-carto.carto-editing.edit-progress :as progress]
            [hive-carto.carto-editing.post-write :as post-write]
            [hive-carto.carto-editing.projection-lock :as plock]
            [hive-carto.carto-editing.reprojection :as reprojection]
            [hive-carto.carto-editing.settled-outcome :as settled-outcome]
            [hive-carto.cartography.admission :as admission]
            [hive-spi.log.ports :as log]
            [hive-carto.carto-editing.post-write-exec :as exec]
            [hive-carto.carto-editing.kg-stage :as kg-stage]))

(defn- legs
  "Index every file of FILES, then re-project them ALL into the KG in one
   call, holding every file's projection lock from the first index read to
   the KG write. -> {:indexes {file Result} :reprojection Result}, the
   re-projection settled against the hashes before and after."
  [files scope]
  (plock/with-projection-locks* files
    (fn []
      (let [before  (plock/disk-hashes files)
            indexes (into {}
                          (map (fn [f]
                                 [f (r/try-effect* :post-write/index-failed
                                      (post-write/*reindex-file!* {:file f :scope scope}))]))
                          files)
            reproj  (r/try-effect* :post-write/reprojection-failed
                      (post-write/*reproject-kg!* (vec files) scope))
            after   (plock/disk-hashes files)]
        {:indexes      indexes
         :reprojection (if (r/ok? reproj)
                         (r/ok (reprojection/settle (:ok reproj) before after))
                         reproj)}))))

(defn- run-pass!
  "Boundary, on a pool thread: collect the legs, decide each file, clear the
   commit's owed marker when the re-projection allows it, persist the settled
   outcome on the commit, and return {:reindex .. :files {file outcome}}."
  [{:keys [files scope commit-id]}]
  (binding [admission/*cancel-token* nil
            admission/*admitted*     nil]
    (try
      (let [{:keys [indexes reprojection]} (legs files scope)
            verdicts (into {} (map (fn [f] [f (outcome/post-write-verdict (get indexes f) reprojection)]))
                           files)
            per-file (into {} (map (fn [[f v]] [f (:outcome v)])) verdicts)
            summary  (outcome/summarize per-file)]
        ;; ONE action-log transact settles the commit: outcome + owed marker.
        (when commit-id
          (kg-stage/timed* nil :settle-record
            #(settled-outcome/settle! commit-id (every? :clear-owed? (vals verdicts)) summary)))
        (assoc summary :files per-file))
      (catch Throwable t
        (log/error "post-write tx pass failed for" (count files) "file(s):" (or (ex-message t) (str t)))
        {:reindex :error
         :reason  (str "post-write pass threw: " (or (ex-message t) t)
                       "; its commit stays owed for reconcile")}))))

(defn- budget-ms
  [cap-ms call-ms]
  (long (max 1 (min cap-ms (if call-ms (- call-ms 1000) cap-ms)))))

(defn- await-own-pass!
  "Run RECEIPT's own pass on a virtual thread and answer within the budget."
  [receipt]
  (let [budget (budget-ms post-write/*reindex-timeout-ms* progress/*call-timeout-ms*)]
    (try
      (let [task (exec/submit! (fn [] (run-pass! receipt)))]
        (some-> post-write/*post-write-tasks* (swap! conj task))
        (let [answer (deref task budget ::pending)]
          (if (= ::pending answer)
            {:reindex :pending :reason (str "reindex deadline " budget " ms exceeded")}
            answer)))
      (catch Throwable t
        {:reindex :error :reason (str (or (ex-message t) t))}))))

(defn await-commit-pass!
  "Run ONE post-write pass for the journaled commit RECEIPT
   ({:files [path] :scope :commit-id}) and return its outcome as far as it is
   known within the budget: {:reindex :indexed|:pending|:error :reason?
   :files {file outcome}?}. Inside an open batch (a `multi`) the commit joins
   the batch's single pass instead (`post-write/defer-files!`) and answers
   `post-write/deferred-outcome`; a closed batch or none runs it here."
  [{:keys [files] :as receipt}]
  (if (empty? files)
    {:reindex :not-attempted :reason "no file changed"}
    (post-write/defer-files! receipt await-own-pass!)))
