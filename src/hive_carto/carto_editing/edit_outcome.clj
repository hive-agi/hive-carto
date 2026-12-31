;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)
(ns hive-carto.carto-editing.edit-outcome
  "Pure projection of the write and index outcomes, and the decision of a
   post-write pass from its legs' Results. Neither a slow index nor an index
   failure can change whether a write landed on disk."
  (:require [malli.core :as m]
            [clojure.string :as str]
            [hive-dsl.result :as r]
            [hive-carto.carto-editing.reprojection :as reprojection]))

(def WriteOutcome
  "Whether a write's bytes landed, as its receipt states it. Closed set:
   :applied landed and was journaled; :applied-unjournaled landed, but the
   journal failed and so did the rollback; :not-applied never landed, or was
   restored."
  [:multi {:dispatch :write}
   [:applied [:map {:closed true} [:write [:= :applied]]]]
   [:applied-unjournaled [:map {:closed true} [:write [:= :applied-unjournaled]]]]
   [:not-applied [:map {:closed true} [:write [:= :not-applied]]]]])

(def IndexEvidence
  "What a post-write pass searched and whether its answer can be trusted.

     :searched       every scope the index leg tried, in order, each
                     {:scope :indexed? [:reason]}
     :forms-indexed  rows the store holds for the file afterwards
     :valid?         true only when the index AND the KG re-projection
                     followed the write, so a qn read now answers from it"
  [:map
   [:searched {:optional true} [:sequential :map]]
   [:forms-indexed {:optional true} [:maybe :int]]
   [:valid? :boolean]])

(def ReindexOutcome
  "What became of a landed write's post-write pass: the single-file index and
   the KG re-projection its journal deferred, as one closed outcome. A reason
   may be any value; `project` renders it as text rather than retract a write
   over an unexpected report. A settled pass carries its `IndexEvidence`."
  [:multi {:dispatch :reindex}
   [:indexed [:map {:closed true} [:reindex [:= :indexed]]
              [:evidence {:optional true} IndexEvidence]]]
   [:pending [:map {:closed true} [:reindex [:= :pending]] [:reason {:optional true} :any]]]
   ;; The index leg followed the write; the KG leg runs on its own and
   ;; settles the commit (its owed marker is the outbox).
   [:deferred [:map {:closed true} [:reindex [:= :deferred]] [:reason {:optional true} :any]
               [:evidence {:optional true} IndexEvidence]]]
   ;; A newer write to the same file took this pass over; its pass settles.
   [:superseded [:map {:closed true} [:reindex [:= :superseded]] [:reason {:optional true} :any]]]
   [:error [:map {:closed true} [:reindex [:= :error]] [:reason :any]
            [:evidence {:optional true} IndexEvidence]]]
   [:not-attempted [:map {:closed true} [:reindex [:= :not-attempted]]]]])

(def EditOutcome
  "One edit's write x index outcome, plus the file, scope and commit-id a
   :next hint names. :journaled? false marks a guarded write that has no
   journal by design (write-form, insert-form, delete-form land through
   :file/write and re-project asynchronously): its :applied write is as
   final as a journaled one, and its hints say so without naming a journal
   or a post-write pass it never had. Absent means journaled."
  [:map {:closed true}
   [:write WriteOutcome]
   [:index ReindexOutcome]
   [:journaled? {:optional true} :boolean]
   [:file {:optional true} [:maybe :string]]
   [:scope {:optional true} [:maybe :string]]
   [:commit-id {:optional true} [:maybe :string]]])

(def ProjectedOutcome
  "The answer fields `project` contributes. :ok? holds exactly when the write
   landed AND was journaled; :next names what to run before trusting the index;
   :index-evidence says what the index searched and whether it is valid."
  [:map {:closed true}
   [:ok? :boolean]
   [:applied? :boolean]
   [:reindexed? :boolean]
   [:write-outcome {:optional true} [:= :applied-unjournaled]]
   [:reason {:optional true} [:= :write-not-applied]]
   [:reindex-pending {:optional true} [:= true]]
   [:kg-pending {:optional true} [:= true]]
   [:reindex-reason {:optional true} :string]
   [:reindex-error {:optional true} :string]
   [:index-evidence {:optional true} IndexEvidence]
   [:next {:optional true} :string]])

(def PassVerdict
  "One post-write pass decided: its outcome, and whether the commit's owed
   KG re-projection marker may be cleared."
  [:map {:closed true}
   [:outcome ReindexOutcome]
   [:clear-owed? :boolean]])

(defn- landed-phrase
  "How a hint names a landed write: journaled, or (:journaled? false) landed
   through the guarded :file/write of a form verb that keeps no journal."
  [{:keys [journaled?]}]
  (if (false? journaled?) "write landed" "write landed and journaled"))

(defn- sync-hint
  "The :next of a landed write whose index failed or never ran: the exact
   carto sync call that re-indexes it. sync requires :scope and takes :paths;
   it ignores a :file, so naming one would send the caller to a no-op."
  [{:keys [file scope] :as outcome}]
  (str (landed-phrase outcome) "; do not retry; run carto sync scope="
       (or scope "<scope>") " paths=[" (or file "<file>") "]"
       " before qn-addressed edits"))

(defn- pending-hint
  "The :next of a landed write whose index is still running: it settles on
   its own, so a sync would index the same file twice. Names where the
   settled outcome and its evidence are read. A form verb's write
   (:journaled? false) re-projects through :file/write, not a post-write
   pass: its settled state is read as the file's :reprojection-owed entry,
   and only an owed file needs the sync."
  [{:keys [scope file commit-id journaled?] :as outcome}]
  (if (false? journaled?)
    (str (landed-phrase outcome) "; do not retry; its KG re-projection of scope "
         (or scope "<scope>") " runs on its own; if carto-editing-status lists "
         (or file "<file>") " under :reprojection-owed, run carto sync scope="
         (or scope "<scope>") " paths=[" (or file "<file>") "]")
    (str (landed-phrase outcome) "; do not retry; the reindex of scope "
         (or scope "<scope>") " is still running and settles on its own, so do"
         " not run carto sync; read its settled outcome and :evidence with"
         " carto-editing-status under :post-write :recent"
         (when commit-id (str " (commit-id " commit-id ")")))))

(def ^:private settling
  "Index outcomes that are not failures: the pass is still on its way
   (:pending), its KG leg runs on its own (:deferred), or a newer write's
   pass took it over (:superseded)."
  #{:pending :deferred :superseded})

(defn- settling-fields
  "Answer fields of an index outcome still settling (REINDEX :pending,
   :deferred or :superseded, with REASON): pending, with its reason, and a
   :deferred one also :kg-pending (the index followed the write, the KG has
   not yet)."
  [reindex reason]
  (cond-> {:reindex-pending true
           :reindex-reason  (if (nil? reason) "reindex still running" (str reason))}
    (= :deferred reindex) (assoc :kg-pending true)))

(defn project
  "Project a write x index outcome into answer fields, total over EditOutcome.
   The receipt alone decides whether bytes landed; indexing is advisory. A
   landed, journaled write is ok whatever its index did. An index still
   settling (:pending, :deferred, :superseded) names where its settled outcome
   is read (`pending-hint`) and is never an error; a :deferred one also says
   :kg-pending true (`settling-fields`). One that failed or never ran names
   the sync that repairs it (`sync-hint`). A write that landed with no journal
   is NOT ok: nothing can undo it, so the caller must look at the file before
   retrying. An unexpected index reason is rendered as text instead of
   retracting a write. A settled pass's evidence is answered as
   :index-evidence."
  [{:keys [write index file] :as outcome}]
  (let [written (:write write)
        reindex (:reindex index)
        reason  (:reason index)
        landed? (= :applied written)]
    (cond-> {:applied?   (contains? #{:applied :applied-unjournaled} written)
             :reindexed? (and landed? (= :indexed reindex))
             :ok?        landed?}
      (and landed? (not= :indexed reindex))
      (assoc :next (if (settling reindex) (pending-hint outcome) (sync-hint outcome)))

      (and landed? (settling reindex))
      (merge (settling-fields reindex reason))

      (and landed? (= :error reindex))
      (assoc :reindex-error (if (nil? reason) "reindex failed" (str reason)))

      (and landed? (:evidence index))
      (assoc :index-evidence (:evidence index))

      (= :applied-unjournaled written)
      (assoc :write-outcome :applied-unjournaled
             :next (str "the write landed with no journal and its rollback failed; check "
                        (or file "the file") " before retrying"))

      (= :not-applied written)
      (assoc :reason :write-not-applied))))

(defn receipt-answer
  "The answer for a COMMAND call that ended before its handler answered (a
   deadline, or a throw at the dispatch boundary), from the call RECEIPT as it
   stood then. A journaled receipt is authoritative: the write landed whatever
   the index is doing, and :next names how the index catches up. So is a
   :landed? receipt: a form verb (write-form, insert-form, delete-form)
   whose guarded :file/write landed, a verb that keeps no journal by design;
   it is projected with :journaled? false. Any other receipt is NOT ok, and
   its own fields say what landed: a write that landed without a journal is
   :applied-unjournaled, never :applied. No receipt means the write's state
   is unknown, not false. Never tells a caller to repeat an uncertain write;
   the receipt's internal :index-outcome and :landed? are not part of the
   answer."
  [command receipt fallback-error]
  (cond
    (or (:journaled? receipt) (true? (:landed? receipt)))
    (merge (dissoc receipt :index-outcome :landed?)
           (project (cond-> {:file      (:file receipt) :scope (:scope receipt)
                             :commit-id (some-> (:commit-id receipt) str)
                             :write     {:write :applied}
                             :index     (or (:index-outcome receipt) {:reindex :pending})}
                      (not (:journaled? receipt)) (assoc :journaled? false))))

    receipt
    (merge {:command       command
            :write-outcome (cond (true? (:applied? receipt))  :applied-unjournaled
                                 (false? (:applied? receipt)) :not-applied
                                 :else                        :unknown)
            :next          (if (true? (:applied? receipt))
                             (str "the write landed without a journal; check "
                                  (:file receipt) " before retrying")
                             "check the file before retrying")}
           (dissoc receipt :index-outcome)
           {:ok? false :error (or (:error receipt) fallback-error)})

    :else
    {:command command :ok? false :applied? nil
     :write-outcome :unknown :reason :write-outcome-unknown
     :error (str fallback-error "; no write receipt yet; check the file before retrying")}))

(defn- index-failure
  "Why the single-file index leg failed, or nil when it answered :ok? true."
  [index]
  (let [answer (:ok index)]
    (cond
      (r/err? index)                   (str "reindex threw: " (:message index))
      (and (map? answer) (:ok? answer)) nil
      :else (str (or (when (map? answer) (:error answer)) "reindex failed")))))

(defn- reprojection-failure
  "Why the KG re-projection leg failed, or nil when it succeeded by
   `reprojection/succeeded?`: a map with no :errors, no :needs-rescan and no
   :superseded files. A truthy answer alone is not success."
  [reprojection]
  (cond
    (r/err? reprojection)
    (str "KG re-projection threw: " (:message reprojection)
         "; its commit stays owed for reconcile")

    :else
    (when-let [why (reprojection/failure (:ok reprojection))]
      (str why "; its commit stays owed for reconcile"))))

(defn- index-evidence
  "The IndexEvidence of a pass from its index leg's Result, with `valid?`
   decided by the caller, or nil when the leg reported neither what it
   searched nor what it indexed."
  [index valid?]
  (let [answer   (when (r/ok? index) (:ok index))
        searched (when (and (map? answer) (sequential? (:searched answer)))
                   (vec (:searched answer)))
        indexed  (when (and (map? answer) (int? (:forms-indexed answer)))
                   (:forms-indexed answer))]
    (when (or searched indexed)
      (cond-> {:valid? (boolean valid?)}
        searched (assoc :searched searched)
        indexed  (assoc :forms-indexed indexed)))))

(defn post-write-verdict
  "Decide one post-write pass from the Results of its two legs: the
   single-file index port's answer and the KG re-projection's.

   :outcome is :indexed only when BOTH followed the write; otherwise an
   :error naming every leg that failed, and why. When the index leg reported
   what it searched or indexed, the outcome carries that as :evidence.
   :clear-owed? holds exactly when the re-projection answered truthy,
   whatever the index did: that is the work the commit's
   :commit/reproject-scope marker owes, and a failed or unfinished
   re-projection must leave it for the reconciler."
  [index reprojection]
  (let [failures (keep identity [(index-failure index)
                                 (reprojection-failure reprojection)])
        evidence (index-evidence index (empty? failures))]
    {:outcome     (cond-> (if (empty? failures)
                            {:reindex :indexed}
                            {:reindex :error :reason (str/join "; " failures)})
                    evidence (assoc :evidence evidence))
     :clear-owed? (nil? (reprojection-failure reprojection))}))

(def deferred-kg-reason
  "The :reason of a pass whose caller was answered after the index leg."
  "indexed; the KG re-projection runs on its own and settles the commit")

(defn index-only-outcome
  "The outcome a caller is answered with once the index leg is done and the
   KG leg is deferred: :error when the index leg failed (the pass cannot end
   :indexed), else :deferred, carrying the leg's evidence marked not yet
   valid (the KG has not followed the write yet)."
  [index]
  (let [failure  (index-failure index)
        evidence (index-evidence index false)]
    (cond-> (if failure
              {:reindex :error :reason failure}
              {:reindex :deferred :reason deferred-kg-reason})
      evidence (assoc :evidence evidence))))

(defn index-leg-outcome
  "The stage outcome of an index leg's Result: :ok only when it would not fail
   `post-write-verdict`, an answer of :ok? false or an error Result is :error."
  [index]
  (if (index-failure index) :error :ok))

(defn reprojection-leg-outcome
  "The stage outcome of a KG re-projection leg's Result: :ok only when
   `reprojection/succeeded?` accepts its report, else :error."
  [reprojection]
  (if (reprojection-failure reprojection) :error :ok))

(defn summarize
  "Pure: fold per-file outcomes ({file ReindexOutcome}) into one outcome:
   :indexed when every file is; :error naming each failed file when any file
   failed (:error, or any outcome that is neither :indexed nor still
   settling); else :pending (some file still settling: :pending, :deferred,
   :superseded), naming those files, since that pass settles on its own and
   must not be retried."
  [per-file]
  (let [why     (fn [pred]
                  (str/join "; " (keep (fn [[f o]]
                                         (when (pred (:reindex o))
                                           (str f ": " (or (:reason o) (name (:reindex o))))))
                                       (sort-by key per-file))))
        failed? (fn [k] (not (or (= :indexed k) (settling k))))]
    (cond
      (every? #(= :indexed (:reindex %)) (vals per-file)) {:reindex :indexed}
      (some (comp failed? :reindex) (vals per-file))      {:reindex :error :reason (why failed?)}
      :else {:reindex :pending :reason (why settling)})))

(m/=> project [:=> [:cat EditOutcome] ProjectedOutcome])

(m/=> post-write-verdict [:=> [:cat :any :any] PassVerdict])

(m/=> receipt-answer [:=> [:cat :string [:maybe :map] :string] :map])

(m/=> summarize [:=> [:cat [:map-of :string [:map [:reindex :keyword]]]] [:map [:reindex :keyword]]])
