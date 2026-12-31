;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.operation-events
  "Neutral Carto operation lifecycle facts for the patch transaction seam.

   Fact builders are pure and return `[event-id payload]`. `emit!` delivers
   facts to the shared hive-events observer seam via requiring-resolve and
   never throws: a missing seam, a missing observer, or an observer failure
   all resolve to nil."
  (:require [clojure.string :as str]
            [hive-carto.carto-editing.bridges :as bridges]
            [hive-dsl.result :as r])
  (:import (java.time Instant)
           (java.util UUID)))

(def planned-event :carto/operation-planned)
(def started-event :carto/operation-started)
(def stage-event :carto/operation-stage)
(def completed-event :carto/operation-completed)
(def failed-event :carto/operation-failed)
(def rolled-back-event :carto/operation-rolled-back)

(def rollback-error-kinds
  "Result :error categories whose transaction restored its file snapshot."
  #{:rollback
    :verify-failed
    :verify-inconclusive
    :load-verify-failed
    :post-verify-failed})

(defn- now-string []
  (str (Instant/now)))

(defn- non-blank
  [value]
  (when (and (string? value) (not (str/blank? value)))
    value))

(defn- token
  [value]
  (cond
    (keyword? value) (non-blank (name value))
    (symbol? value) (non-blank (name value))
    :else (non-blank value)))

(def ^:dynamic *actor-id*
  "Actor id the carto tool boundary resolved for the call in flight, or nil.

   `operation-context` stamps it as :actor/id when the caller passes no
   :actor-id of its own. Bound by `hive-carto.cartography.tools/handle-codebase-map`."
  nil)

(defn operation-context
  "Correlation-stable descriptor for one patch transaction.

   Reads :operation :command :scope :preview? :correlation-id :actor-id.
   :actor/id is the caller's :actor-id, else `*actor-id*`, else \"carto\".
   Returns the payload prefix every fact of that transaction carries."
  [{:keys [operation command scope preview? correlation-id actor-id]}]
  (let [id (or (non-blank correlation-id) (str (UUID/randomUUID)))
        command (or (token command) (token operation) "apply-patch!")]
    {:correlation/id id
     :op/id id
     :op/command command
     :operation command
     :scope (or (non-blank scope) "unknown")
     :preview? (boolean preview?)
     :actor/id (or (token actor-id) (token *actor-id*) "carto")
     :time/started-at (now-string)}))

(defn snapshot-refs
  "Digest references for a `{path content}` rollback snapshot.
   Non-string content marks a file that did not exist before the
   transaction. Ordered by path."
  [snapshot]
  (->> snapshot
       (keep (fn [[path content]]
               (when-let [path (non-blank path)]
                 (if (string? content)
                   {:path path
                    :sha256 (bridges/sha256 content)
                    :bytes (count (.getBytes ^String content "UTF-8"))}
                   {:path path
                    :absent? true}))))
       (sort-by :path)
       vec))

(defn absent-paths
  "Paths in SNAPSHOT that did not exist before the transaction."
  [snapshot]
  (->> snapshot
       (keep (fn [[path content]]
               (when-not (string? content)
                 (non-blank path))))
       sort
       vec))

(defn- fact
  [context event-id stage status payload]
  [event-id
   (merge (select-keys context [:correlation/id :op/id :op/command :operation
                                :scope :preview? :actor/id :time/started-at])
          {:stage stage
           :status status
           :time/observed-at (now-string)}
          payload)])

(defn planned-fact
  "Intent fact for a preview transaction."
  [context payload]
  (fact context planned-event :intent :planned payload))

(defn started-fact
  "Apply fact emitted once the rollback snapshot is held."
  [context payload]
  (fact context started-event :apply :running payload))

(defn stage-fact
  "Intermediate fact for STAGE within a running transaction."
  [context stage payload]
  (fact context stage-event stage :running payload))

(defn completed-fact
  [context payload]
  (fact context completed-event :succeeded :succeeded payload))

(defn failed-fact
  [context payload]
  (fact context failed-event :failed :failed payload))

(defn rolled-back-fact
  [context payload]
  (fact context rolled-back-event :rolled-back :rolled-back payload))

(defn verification-of
  "Verification report derived from a successful apply payload."
  [data]
  (let [load-verify (:load-verify data)
        checks (cond-> []
                 (contains? data :verified?)
                 (conj {:id "isomorphism"
                        :status (if (:verified? data) :passed :not-run)})

                 (map? load-verify)
                 (conj {:id "load-verify"
                        :status (if (:load-ok? load-verify) :passed :failed)})

                 (contains? data :post-verify)
                 (conj {:id "post-verify" :status :passed}))]
    {:status (cond
               (empty? checks) :not-run
               (some #(= :failed (:status %)) checks) :failed
               :else :passed)
     :checks checks}))

(defn- change-fields
  "The diff fields a result supplies (:diff, :diff-truncated?, :file-deltas),
   as a terminal fact carries them. Empty when the result states no change."
  [result]
  (cond-> {}
    (string? (:diff result))
    (assoc :diff (:diff result)
           :diff-truncated? (boolean (:diff-truncated? result)))
    (seq (:file-deltas result))
    (assoc :file-deltas (vec (:file-deltas result)))))

(defn terminal-facts
  "Facts closing the transaction described by CONTEXT with RESULT.

   A preview closes at its planned fact and adds nothing. A restored
   transaction emits a failure fact followed by a rollback fact. A terminal
   fact carries the unified diff and per-file changes the result supplies
   (:diff, :diff-truncated?, :file-deltas; see `change-fields`) so a
   timeline reader sees the change and not only its paths: on the ok data of
   a completed transaction, and on a failed result whose edit nonetheless
   changed a file, as a raw splice that landed with no journal and whose
   rollback failed does. (A raw splice that landed and was journaled
   completes even when its index did not follow.)"
  [context result]
  (cond
    (:preview? context)
    []

    (r/ok? result)
    (let [data (:ok result)
          files (vec (:files-changed data))]
      [(completed-fact context
                       (merge {:files files
                               :paths files
                               :ops-executed (:ops-executed data)
                               :verification (verification-of data)
                               :time/finished-at (now-string)
                               :summary (str (:op/command context) " succeeded")}
                              (change-fields data)))])

    (r/err? result)
    (let [kind (:error result)
          finished (now-string)
          failed (failed-fact
                  context
                  (merge {:error kind
                          :verification {:status :failed
                                         :summary (str kind)
                                         :checks [{:id "transaction" :status :failed}]}
                          :time/finished-at finished
                          :summary (str (:op/command context)
                                        " failed: "
                                        (token kind))}
                         (change-fields result)))]
      (if (contains? rollback-error-kinds kind)
        [failed
         (rolled-back-fact
          context
          {:error kind
           :rollback-ok? (boolean (:rollback-ok? result))
           :time/finished-at finished
           :summary (str (:op/command context)
                         " rolled back: "
                         (if (:rollback-ok? result) "restored" "incomplete"))})]
        [failed]))

    :else
    []))

(defn notify!
  "Deliver one `[event-id payload]` fact to the hive-events observer seam.
   Returns the notified-observer count, or nil when the seam is absent."
  [[event-id payload :as event]]
  (r/rescue nil
    (when (and (keyword? event-id) (map? payload))
      (when-let [notify (bridges/try-resolve 'hive.events.observer/notify!)]
        (notify event-id {:coeffects {:event event
                                      :now (:time/observed-at payload)}})))))

(defn emit!
  "Deliver every fact in FACTS. Always returns nil."
  [facts]
  (r/rescue nil
    (run! notify! facts))
  nil)
