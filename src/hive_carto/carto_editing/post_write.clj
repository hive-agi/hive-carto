;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)
(ns hive-carto.carto-editing.post-write
  "The post-write pass of a landed, journaled edit: index the file, then
   perform the KG re-projection its journal deferred. It runs on a bounded
   pool, outside every file lock, and is never cancelled: the caller waits
   up to a budget, answers :pending past it, and the pass finishes on its own.

   The commit's owed :commit/reproject-scope is cleared only when the
   re-projection succeeded by `reprojection/succeeded?`, the contract
   append-action-commit! and reconcile-unreprojected-commits! keep; a failed,
   superseded, rejected or unfinished pass leaves it owed for the
   reconciler. The pass holds the file's projection lock (`projection-lock`)
   from its index read to its KG write. The ports are dynamic Vars holding
   Vars, so hot reload and test bindings reach every call."
  (:require [hive-dsl.result :as r]
            [hive-carto.artisan.action-algebra.commit :as commit]
            [hive-carto.artisan.carto.apply.propagation :as propagation]
            [hive-carto.carto-editing.edit-outcome :as outcome]
            [hive-carto.carto-editing.edit-progress :as progress]
            [hive-carto.carto-editing.post-write-exec :as exec]
            [hive-carto.carto-editing.projection-lock :as plock]
            [hive-carto.carto-editing.reprojection-owed :as owed]
            [hive-carto.cartography.slots :as slots]
            [hive-carto.carto-editing.reprojection :as reprojection]
            [hive-carto.cartography.admission :as admission]
            [hive-spi.log.ports :as log]
            [hive-carto.carto-editing.settled-outcome :as settled-outcome]
            [hive-carto.carto-editing.write-stage :as stage]
            [clojure.java.io :as io]
            [hive-carto.carto-editing.kg-stage :as kg-stage]
            [hive-carto.carto-editing.file-guard :as fg]
            [malli.core :as m]))

(def ^:dynamic *reindex-file!*
  "Single-file index port, (fn [{:keys [file scope]}]) -> {:ok? ...}. Holds the
   Var, not its current function value, so hot reload and test bindings reach
   every call."
  #'propagation/index-file-now!)

(def ^:dynamic *reproject-kg!*
  "KG re-projection port, (fn [files scope]) -> a scan report that
   `reprojection/succeeded?` accepts once the files' snippets, call edges and
   per-file edge sweep follow the write. Holds the Var, as `*reindex-file!*`
   does."
  #'commit/refresh-carto-kg!)

(def ^:dynamic *reindex-timeout-ms*
  "How long a caller waits for the pass at most: well below the call's
   default 120s budget."
  30000)

(def ^:dynamic *post-write-tasks*
  "nil, or an atom collecting the Future of every pass submitted, so a caller
   that must not outlive that work (a test's teardown) can await it. The pool
   owns the pass either way; production binds nothing and awaits nothing,
   which is safe because a pass that never finishes leaves its commit owed
   for reconcile."
  nil)

(defn- record!
  "Record OUTCOME as the call receipt's :index-outcome. An unsettled outcome
   (:pending, or :deferred, the caller's answer before the KG leg) never
   overwrites one the pass already settled."
  [outcome]
  (when progress/*receipt*
    (swap! progress/*receipt* update :index-outcome
           (fn [prior]
             (if (and (#{:pending :deferred} (:reindex outcome))
                      (some? prior)
                      (not (#{:pending :deferred} (:reindex prior))))
               prior
               outcome)))))

(defonce ^:private mailbox
  ;; {canonical-file {:token n :commits {commit-id token}}}: the newest pass
  ;; token per file, and the commits whose KG leg is still owed by a pass of
  ;; that file (a superseded pass hands its commits to the newest one).
  (atom {}))

(defn- enlist!
  "Register a new pass for FILE (with COMMIT-ID when it has one). -> its token."
  [file commit-id]
  (let [k (fg/canonical-path file)]
    (-> (swap! mailbox update k
               (fn [{:keys [token] :as slot}]
                 (let [t (inc (or token 0))]
                   (cond-> (assoc slot :token t)
                     commit-id (assoc-in [:commits commit-id] t)))))
        (get-in [k :token]))))

(defn- superseded?
  "True when a newer pass than TOKEN was registered for FILE."
  [file token]
  (< token (get-in @mailbox [(fg/canonical-path file) :token] 0)))

(defn- take-commits!
  "Remove and answer FILE's owed commits registered at or before TOKEN."
  [file token]
  (let [k (fg/canonical-path file)
        [old _] (swap-vals! mailbox update-in [k :commits]
                            (fn [cs] (into {} (remove (fn [[_ t]] (<= t token))) cs)))]
    (vec (keep (fn [[c t]] (when (<= t token) c)) (get-in old [k :commits])))))

(defn- index-leg
  "The index leg of FILE's pass TOKEN, under the :index gate and FILE's
   projection lock: nil when a newer pass superseded it, else
   [before-hashes index-Result]. The gate wait is the :pool-wait KG stage
   (the virtual thread itself is never waited for), the lock wait :lock-wait."
  [file scope token]
  (let [t-gate (System/nanoTime)]
    (exec/with-gate* :index
      (fn []
        (kg-stage/record! :pool-wait (- (System/nanoTime) t-gate) :ok)
        (let [t-lock (System/nanoTime)]
          (plock/with-projection-locks* [file]
            (fn []
              (kg-stage/record! :lock-wait (- (System/nanoTime) t-lock) :ok)
              (when-not (superseded? file token)
                [(plock/disk-hashes [file])
                 (stage/timed* :reindex outcome/index-leg-outcome
                   #(r/try-effect* :post-write/index-failed
                      (*reindex-file!* {:file file :scope scope})))]))))))))

(defn- kg-leg
  "The KG leg: FILE re-projected through the group-commit writer, its report
   settled against BEFORE (hashes read before the index leg) and the hashes
   after the KG write, so bytes a newer write replaced never count."
  [file scope before]
  (stage/timed* :kg-pass outcome/reprojection-leg-outcome
    (fn []
      (let [{:keys [result]} (exec/kg-leg! *reproject-kg!* [file] scope)
            after            (plock/disk-hashes [file])
            k                (fg/canonical-path file)]
        (if (r/ok? result)
          (r/ok (reprojection/settle (:ok result) (select-keys before [k])
                                     (select-keys after [k])))
          result)))))

(def ^:dynamic *settled-capacity*
  "How many settled passes `recent-settled` remembers."
  64)

(defonce ^:private settled
  (atom ()))

(defn- remember-settled!
  "Record one settled pass, newest first, keeping `*settled-capacity*`, and
   settle its commit in the action log in ONE transact
   (`settled-outcome/settle!`, under the :journal gate): the outcome persisted
   so it outlives this process and, with CLEAR-OWED?, the owed re-projection
   marker cleared. A multi-file commit's pass is remembered with its :files."
  [{:keys [file files scope commit-id]} outcome clear-owed?]
  (when commit-id
    (exec/with-gate* :journal
      #(kg-stage/timed* nil :settle-record
         (fn [] (settled-outcome/settle! commit-id clear-owed? outcome)))))
  (swap! settled
         (fn [xs]
           (take *settled-capacity*
                 (cons (cond-> {:commit-id  (some-> commit-id str)
                                :file       (or file (first files))
                                :scope      scope
                                :settled-at (System/currentTimeMillis)
                                :outcome    outcome}
                         (seq files) (assoc :files (vec files)))
                       xs)))))

(defn recent-settled
  "The post-write passes that settled in this process, newest first, as
   {:commit-id :file :scope :settled-at :outcome}; the outcome carries its
   IndexEvidence when the index leg reported one. With `commit-id`, only
   that commit's passes, falling back to the outcome persisted on the commit
   ({:commit-id :outcome :source :store}) when this process did not run it.
   A pass the caller saw as :pending lands here when it finishes."
  ([] (vec @settled))
  ([commit-id]
   (or (not-empty (filterv #(= (str commit-id) (:commit-id %)) @settled))
       (if-let [outcome (settled-outcome/lookup commit-id)]
         [{:commit-id (str commit-id) :outcome outcome :source :store}]
         []))))

(defn- superseded-outcome
  "The outcome of a pass a newer write to FILE superseded."
  [file]
  {:reindex :superseded
   :reason  (str "a newer write to " file " superseded this pass; its pass"
                 " settles the commit")})

(defn- settle-handed!
  "Settle every commit in HANDED (those superseded passes of the same file
   handed over) with OUTCOME, marker cleared, in ONE action-log transact
   under the :journal gate: their `settled-outcome/end-of-pass-tx` values
   batched (group commit). Never throws; a failed write leaves them owed."
  [handed outcome]
  (when (seq handed)
    (let [{:keys [query transact!]} settled-outcome/*journal*]
      (exec/with-gate* :journal
        #(kg-stage/timed* nil :settle-record
           (fn []
             (r/rescue nil
               (let [tx (into [] (mapcat (fn [c]
                                           (settled-outcome/end-of-pass-tx
                                            c (some? (query '[:find ?e . :in $ ?id
                                                               :where [?e :commit/id ?id]]
                                                             (str c)))
                                            true outcome)))
                              handed)]
                 (when (seq tx) (transact! tx))))))))))

(defn- debounce!
  "Sleep the per-file debounce ceiling, so a burst of writes to one file
   within it projects once."
  []
  (let [ms (long (or (:debounce-ms (exec/sizes)) 0))]
    (when (pos? ms) (Thread/sleep ms))))

(defn- finish-pass
  "The rest of pass TOKEN of RECEIPT's file once its index leg is done
   (BEFORE hashes, INDEX Result): wait the debounce, then, unless a newer
   pass superseded this one, run the KG leg and let
   `outcome/post-write-verdict` decide. When the verdict clears the owed
   marker, the commits superseded passes handed over are settled too.
   -> [outcome clear-owed?]."
  [{:keys [file scope commit-id]} token before index]
  (debounce!)
  (if (superseded? file token)
    [(superseded-outcome file) false]
    (let [reprojection (kg-leg file scope before)
          {:keys [outcome clear-owed?]} (outcome/post-write-verdict index reprojection)]
      (when clear-owed?
        (settle-handed! (remove #{commit-id} (take-commits! file token)) outcome))
      [outcome (boolean clear-owed?)])))

(defn- run-pass!
  "Boundary, on a virtual thread: pass TOKEN of RECEIPT's file. The index leg
   runs first (`index-leg`); its Result is delivered to INDEX-DONE, which is
   what a caller waits for. Then `finish-pass`: the per-file debounce, the KG
   leg (`kg-leg`) and `outcome/post-write-verdict`. A pass a newer write of
   the same file superseded stops at the next check and answers :superseded:
   its commits are handed to the newest pass, which clears them when it
   succeeds. The outcome is recorded on the call receipt and in
   `recent-settled`, and returned.

   The pass runs with `admission/*cancel-token*` and `admission/*admitted*`
   bound to nil: the caller's timeout never cancels it. Anything thrown at
   this edge, an Error included, settles as {:reindex :error}, is logged once,
   and leaves the commits owed."
  [{:keys [file scope] :as receipt} token index-done]
  (binding [admission/*cancel-token* nil
            admission/*admitted*     nil]
    (let [[outcome clear-owed?]
          (try
            (if-let [[before index] (index-leg file scope token)]
              (do (deliver index-done index)
                  (finish-pass receipt token before index))
              [(superseded-outcome file) false])
            (catch Throwable t
              (log/error "post-write pass failed for" file ":" (or (ex-message t) (str t)))
              [{:reindex :error
                :reason  (str "post-write pass threw: " (or (ex-message t) t)
                              "; its commit stays owed for reconcile")}
               false])
            (finally
              (deliver index-done nil)))]
      (when (and (not clear-owed?) (:stuck-since (slots/graph-write-health)))
        (owed/mark! file scope "Carto graph store :carto is stuck"))
      (record! outcome)
      (remember-settled! receipt outcome clear-owed?)
      outcome)))

(defn- budget-ms
  "How long the caller waits: the cap, cut to one second under the call's own
   budget when it has one, never below 1 ms."
  [cap-ms call-ms]
  (long (max 1 (min cap-ms (if call-ms (- call-ms 1000) cap-ms)))))

(def ^:dynamic *batch*
  "nil, or the Batch the passes of this thread are deferred to
   (`with-deferred-passes`). Conveyed into the threads a dispatch hops to,
   so a handler on the multi executor defers into the batch that bound it."
  nil)

(defrecord Batch [state])

(defn- new-batch
  "An open Batch: {:open? true :receipts []}."
  []
  (->Batch (atom {:open? true :receipts []})))

(defn- defer!
  "Add RECEIPT to BATCH when it is still open. -> true when deferred, false
   when the batch is already closed (the caller must run the pass itself)."
  [{:keys [state]} receipt]
  (let [[old _] (swap-vals! state (fn [{:keys [open?] :as s}]
                                    (if open? (update s :receipts conj receipt) s)))]
    (boolean (:open? old))))

(defn- take-receipts!
  "Remove and answer the receipts deferred to BATCH so far; with CLOSE?, the
   batch is closed in the same step, so a later defer is refused."
  [{:keys [state]} close?]
  (let [[old _] (swap-vals! state (fn [s] (cond-> (assoc s :receipts [])
                                            close? (assoc :open? false))))]
    (:receipts old)))

(defn deferred-count
  "How many receipts BATCH holds deferred right now."
  [batch]
  (count (some-> batch :state deref :receipts)))

(defn batch-open?
  "True while BATCH accepts deferred passes."
  [batch]
  (boolean (some-> batch :state deref :open?)))

(def deferred-reason
  "The :reason of a pass deferred to its batch's pass."
  "post-write pass deferred to the batch pass")

(def deferred-outcome
  "What `await-pass!` answers for a pass its batch took over."
  {:reindex :pending :reason deferred-reason})

(def ^:dynamic *batch-timeout-ms*
  "How long a batch waits for one of its passes at most."
  60000)

(def ^:dynamic *batch-deadline-ms*
  "nil, or the epoch ms by which the enclosing batch must answer. A batch
   pass is never awaited past it."
  nil)

(defn canonical-path
  "FILE's canonical path, or its string form when it cannot be resolved."
  [file]
  (try (.getCanonicalPath (io/file (str file)))
       (catch Exception _ (str file))))

(defn- receipt-files
  "The canonical files RECEIPT covers: its :files (a multi-file commit) or
   its one :file."
  [{:keys [file files]}]
  (mapv canonical-path (if (seq files) files [file])))

(defn- index-legs
  "One Result per file of FILES: each indexed through `*reindex-file!*`."
  [files scope]
  (into {}
        (map (fn [f]
               [f (stage/timed* :reindex outcome/index-leg-outcome
                    #(r/try-effect* :post-write/index-failed
                       (*reindex-file!* {:file f :scope scope})))]))
        files))

(defn- scope-legs
  "Collect both legs for FILES of one SCOPE: an index Result per file, under
   the :index gate and all their projection locks, then ONE KG
   re-projection over them all through the group-commit writer (`exec/kg-leg!`,
   under the :kg gate, outside the projection locks, which the KG port takes
   itself). -> {file [index reprojection]}, each file's reprojection settled
   against its own hash before the index read and after the KG write."
  [files scope]
  (let [[before indexes]
        (exec/with-gate* :index
          #(plock/with-projection-locks* files
             (fn [] [(plock/disk-hashes files) (index-legs files scope)])))
        reprojection (stage/timed* :kg-pass outcome/reprojection-leg-outcome
                       #(:result (exec/kg-leg! *reproject-kg!* (vec files) scope)))
        after        (plock/disk-hashes files)]
    (into {}
          (map (fn [f]
                 (let [k (canonical-path f)]
                   [f [(get indexes f)
                       (if (r/ok? reprojection)
                         (r/ok (reprojection/settle (:ok reprojection)
                                                    (select-keys before [k])
                                                    (select-keys after [k])))
                         reprojection)]])))
          files)))

(defn- settle-receipt!
  "Decide RECEIPT from its files' LEGS ({file [index reprojection]}),
   remember it and settle its commit (outcome plus, when every file's verdict
   allows it, the owed marker cleared) in one action-log transact.
   -> {canonical-file ReindexOutcome}. A one-file receipt settles with its
   file's outcome, a multi-file one with their `outcome/summarize`."
  [receipt legs]
  (let [verdicts (into {} (map (fn [f] (let [[index reprojection] (get legs f)]
                                         [f (outcome/post-write-verdict index reprojection)])))
                       (receipt-files receipt))
        per-file (update-vals verdicts :outcome)
        settled  (if (= 1 (count per-file)) (val (first per-file)) (outcome/summarize per-file))]
    (remember-settled! receipt settled (every? :clear-owed? (vals verdicts)))
    per-file))

(defn- scope-pass!
  "One SCOPE's share of a batch pass: both legs over the union of GROUP's
   files, then each receipt settled from them. -> {canonical-file
   ReindexOutcome}. A throw settles as :error only the receipts of GROUP not
   settled yet, leaving their commits owed; what another scope settled keeps
   its own outcome. Settling them can itself fail (a :journal gate timeout):
   that is rescued, so a throw never leaves this scope. A file shared by a
   settled and an unsettled receipt answers the :error, because a commit on
   it stays owed."
  [scope group]
  (let [done (volatile! {})
        left (volatile! group)]
    (try
      (let [legs (scope-legs (vec (distinct (mapcat receipt-files group))) scope)]
        (doseq [receipt group]
          (vswap! done merge (settle-receipt! receipt legs))
          (vswap! left rest))
        @done)
      (catch Throwable t
        (log/error "batch post-write pass failed for scope" scope ":" (or (ex-message t) (str t)))
        (let [outcome {:reindex :error
                       :reason  (str "batch post-write pass threw: " (or (ex-message t) t)
                                     "; its commits stay owed for reconcile")}]
          (doseq [{:keys [scope] :as receipt} @left]
            (when (:stuck-since (slots/graph-write-health))
              (doseq [file (receipt-files receipt)]
                (owed/mark! file scope "Carto graph store :carto is stuck")))
            (r/rescue nil (remember-settled! receipt outcome false)))
          (merge @done (zipmap (mapcat receipt-files @left) (repeat outcome))))))))

(defn- run-batch-pass!
  "Boundary, on a pool thread: one pass over the union of RECEIPTS' files, per
   scope (`scope-pass!`), every file indexed and projected once however many
   receipts name it, then every receipt settled from its files' legs.
   -> {canonical-file ReindexOutcome}. A throw in one scope settles only that
   scope's unsettled receipts as :error; every other scope keeps its own."
  [receipts]
  (binding [admission/*cancel-token* nil
            admission/*admitted*     nil]
    (reduce (fn [acc [scope group]] (merge acc (scope-pass! scope group)))
            {}
            (group-by :scope receipts))))

(defn flush-budget-ms
  "How long a flush may wait: `*batch-timeout-ms*`, cut to the call's own
   budget (`budget-ms`) and to the time left before DEADLINE-MS less one
   second, never below 1 ms."
  [now-ms deadline-ms]
  (let [budget (budget-ms *batch-timeout-ms* progress/*call-timeout-ms*)]
    (long (max 1 (if deadline-ms
                   (min budget (- (long deadline-ms) (long now-ms) 1000))
                   budget)))))

(defn flush-batch!
  "Run ONE post-write pass for RECEIPTS and wait for it within
   `flush-budget-ms`.
   -> {canonical-file ReindexOutcome}: :pending for every file past the
   budget (the pass still settles on its own), :error when the pool rejects
   it. Never throws, never un-lands a write."
  [receipts]
  (if (empty? receipts)
    {}
    (let [budget  (flush-budget-ms (System/currentTimeMillis) *batch-deadline-ms*)
          files   (distinct (mapcat receipt-files receipts))
          for-all (fn [outcome] (zipmap files (repeat outcome)))]
      (stage/timed* :batch-pass
        (fn [outcomes] (if (every? #(= :indexed (:reindex %)) (vals outcomes)) :ok :error))
        (fn []
          (try
            (let [task (exec/submit! (fn [] (run-batch-pass! receipts)))]
              (some-> *post-write-tasks* (swap! conj task))
              (let [answer (deref task budget ::pending)]
                (if (= ::pending answer)
                  (for-all {:reindex :pending
                            :reason (str "batch reindex deadline " budget " ms exceeded")})
                  answer)))
            (catch Throwable t
              (for-all {:reindex :error :reason (str (or (ex-message t) t))}))))))))

(defn- flush-into!
  "Flush what BATCH holds deferred (closing it with CLOSE?) and keep the
   outcomes on the batch, a later flush winning per file. -> those outcomes."
  [{:keys [state] :as batch} close?]
  (let [outcomes (flush-batch! (take-receipts! batch close?))]
    (swap! state update :outcomes merge outcomes)
    outcomes))

(defn with-deferred-passes
  "Call (F flush!) with every post-write pass it causes deferred to one Batch.
   `flush!` runs ONE pass over the files deferred so far (`flush-batch!`).
   When F returns OR throws, the batch is closed and whatever is still
   deferred is flushed; a pass deferred after that runs inline in
   `await-pass!`, never dropped.
   -> {:value (F flush!) :outcomes {canonical-file ReindexOutcome}}, every
   flush of the batch, a later one winning per file. A throw from F is
   rethrown after the flush.
   Nested inside an open batch, F joins it: its flush! flushes the outer
   batch, whose answer carries those outcomes too, and only the outermost
   call closes it."
  [f]
  (if (batch-open? *batch*)
    (let [outer   *batch*
          flushed (atom {})
          flush!  (fn [] (swap! flushed merge (flush-into! outer false)))]
      {:value (f flush!) :outcomes @flushed})
    (let [batch  (new-batch)
          flush! (fn [] (flush-into! batch false))
          value  (try
                   (binding [*batch* batch] (f flush!))
                   (finally (flush-into! batch true)))]
      {:value value :outcomes (or (:outcomes @(:state batch)) {})})))

(def ^:dynamic *wait-kg?*
  "When true, a caller waits for the whole pass, KG leg included (bounded by
   `*reindex-timeout-ms*`), as before CWF-1. Default false: the caller is
   answered once the index leg is done, and the KG leg settles the commit on
   its own. A receipt's own :wait-kg? wins."
  false)

(defn- kg-wait?
  "Whether RECEIPT's caller waits for the KG leg: the receipt's own
   :wait-kg? when it has one, else `*wait-kg?*`."
  [receipt]
  (if (contains? receipt :wait-kg?) (boolean (:wait-kg? receipt)) *wait-kg?*))

(defn- await-task
  "TASK's answer within BUDGET ms, or a :pending outcome naming the deadline."
  [task budget]
  (let [answer (deref task budget ::pending)]
    (if (= ::pending answer)
      {:reindex :pending :reason (str "reindex deadline " budget " ms exceeded")}
      answer)))

(defn- await-answer
  "The caller's answer for the pass running as TASK, within BUDGET ms: with
   WAIT-KG? the whole pass; else the index leg (INDEX-DONE) answered as
   `edit-outcome/index-only-outcome`. A pass that ended before its index leg
   (superseded, or thrown) answers its own outcome."
  [task index-done wait-kg? budget]
  (if wait-kg?
    (await-task task budget)
    (let [index (deref index-done budget ::pending)]
      (cond
        (= ::pending index) {:reindex :pending
                             :reason (str "reindex deadline " budget " ms exceeded")}
        (some? index)       (outcome/index-only-outcome index)
        :else               (await-task task budget)))))

(defn- start-own-pass!
  "Enlist RECEIPT's pass for its file (`enlist!`) and start it on its own
   virtual thread. -> [task index-done]."
  [{:keys [file commit-id] :as receipt}]
  (let [token      (enlist! file commit-id)
        index-done (promise)
        task       (exec/submit! (fn [] (run-pass! receipt token index-done)))]
    (some-> *post-write-tasks* (swap! conj task))
    [task index-done]))

(defn- await-own-pass!
  "Start RECEIPT's own pass on its own virtual thread and answer within the
   budget: once the index leg is done (`edit-outcome/index-only-outcome`,
   :deferred), or, with :wait-kg?, once the whole pass is (`await-answer`).
   A newer write to the same file supersedes this pass (`enlist!`)."
  [receipt]
  (let [budget   (budget-ms *reindex-timeout-ms* progress/*call-timeout-ms*)
        wait-kg? (kg-wait? receipt)
        receipt  (dissoc receipt :wait-kg?)
        awaited  (stage/timed* :post-write
                   (fn [o] (if (= :error (:reindex o)) :error :ok))
                   (fn []
                     (try
                       (let [[task index-done] (start-own-pass! receipt)]
                         (record! {:reindex :pending :reason "post-write index running"})
                         (await-answer task index-done wait-kg? budget))
                       (catch Throwable t
                         {:reindex :error :reason (str (or (ex-message t) t))}))))]
    (record! awaited)
    (or (some-> progress/*receipt* deref :index-outcome) awaited)))

(defn await-pass!
  "Run the post-write pass for the journaled write RECEIPT ({:file :scope
   :commit-id}) and return its ReindexOutcome as far as it is known within the
   budget. The call receipt follows it: :pending once submitted, the settled
   outcome when the pass finishes, even after this returned. A saturated pool
   rejects the pass outright: an :error that says so, with the marker owed.

   While an open `*batch*` is bound, RECEIPT joins it and the answer is
   `deferred-outcome`; the batch's pass settles it. A closed batch takes
   nothing: the pass runs here, as without a batch."
  [receipt]
  (if (and *batch* (defer! *batch* receipt))
    (do (record! deferred-outcome)
        deferred-outcome)
    (await-own-pass! receipt)))

(defn defer-files!
  "Join the open `*batch*` with the journaled commit RECEIPT
   ({:files [path] :scope :commit-id}), every file of it passed once by the
   batch's pass, and answer `deferred-outcome`. With no batch bound, or one
   already closed, nothing is deferred: the pass runs here as
   (RUN-INLINE receipt), and its answer is returned. The only way a caller
   outside this namespace defers into a batch; the batch's shape stays
   private."
  [receipt run-inline]
  (if (and *batch* (seq (:files receipt)) (defer! *batch* receipt))
    (do (record! deferred-outcome)
        deferred-outcome)
    (run-inline receipt)))

(m/=> defer-files! [:=> [:cat [:map [:files [:sequential :string]]] ifn?] :map])

