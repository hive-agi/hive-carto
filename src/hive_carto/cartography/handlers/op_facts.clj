;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.op-facts
  "Attributed `:carto/operation-*` facts for structural edits that do NOT
   transact through `patch-apply/apply-patch!`.

   `with-operation-facts` brackets one handler call: a started fact before the
   edit and the `operation-events/terminal-facts` closing pair after, each one
   stamped with the actor the carto tool boundary bound. A preview emits its
   planned fact and no terminal fact, exactly as the apply-patch! path does.
   Fact delivery is isolated: it can neither fail nor alter the edit."
  (:require [clojure.string :as str]
            [hive-dsl.result :as r]
            [hive-carto.carto-editing.operation-events :as ops]
            [hive-carto.cartography.handlers.common :as common]
            [hive-carto.carto-editing.file-diff :as file-diff]))

(defn- present
  [value]
  (when (and (string? value) (not (str/blank? value))) value))

(defn- refusal
  "The refusal an MCP envelope reports, or nil when it reports success.

   An undecodable envelope is not a refusal: absence of evidence is not
   evidence of failure, and a fabricated failure fact would be worse than a
   missing one."
  [payload]
  (when (map? payload)
    (cond
      (contains? payload :error) (let [cause (:error payload)]
                                   (or (present cause) (pr-str cause)))
      (false? (:ok payload))     "refused"
      (false? (:ok? payload))    "refused"
      :else nil)))

(defn- files-touched
  [file payload]
  (vec (distinct (keep present [(:file payload) file]))))

(def ^:dynamic *pre-images*
  "Atom of {path pre-image} the bracket in flight holds, or nil outside one.
   `with-operation-facts` binds it; `hold-pre-image!` fills it."
  nil)

(defn hold-pre-image!
  "Hold PATH's content as it is NOW, before the edit writes it, in the bracket
   in flight; the terminal fact's diff is computed against it. A handler calls
   this at the point it has resolved the file it is about to write, which is
   the only place that knows the file without a second resolution. A path
   already held keeps its earlier image; outside a bracket, or with a blank
   path, nothing happens. Returns PATH, so it composes at the call site."
  [path]
  (when (and *pre-images* (present path))
    (swap! *pre-images*
           (fn [held]
             (if (contains? held path)
               held
               (assoc held path (or (file-diff/read-now path) ::absent))))))
  path)

(defn- closing-facts
  "The facts closing a non-preview bracket for COMMAND, from the handler's
   PAYLOAD and the REFUSED reason `refusal` read from it.

   A raw splice is classified by its write receipt before any refusal: one
   that landed AND was journaled completes, 'applied and indexed' or
   'applied, not indexed', because an unfinished index is not a refused edit;
   one that landed with no journal (journal and rollback both failed) fails,
   naming exactly that. Every other outcome closes as `refusal` decides."
  [context command payload refused touched change]
  (let [landed? (and (= "raw-splice" command) (true? (:applied? payload)))]
    (cond
      (and landed? (true? (:journaled? payload)))
      (let [indexed? (true? (:reindexed? payload))
            outcome  (if indexed? "applied and indexed" "applied, not indexed")
            status   (if indexed? :passed :not-run)]
        (mapv (fn [[event-id fact]]
                [event-id (assoc fact
                                 :summary (str command " " outcome)
                                 :verification {:status  status
                                                :summary outcome
                                                :checks  [{:id "reindex" :status status}]})])
              (ops/terminal-facts context
                                  (r/ok (merge {:files-changed touched :ops-executed 1}
                                               change)))))

      landed?
      (ops/terminal-facts context
                          (r/err "applied, not journaled; rollback failed" (or change {})))

      refused
      (ops/terminal-facts context (r/err refused (or change {})))

      :else
      (ops/terminal-facts context
                          (r/ok (merge {:files-changed touched :ops-executed 1}
                                       change))))))

(defn with-operation-facts
  "Run BODY-FN bracketed by attributed operation facts for COMMAND.

   Reads :command :scope :preview? :file. Returns BODY-FN's value unchanged;
   a throw is reported as a failure fact and rethrown.

   The terminal fact carries the unified diff and file change the edit made,
   the same way an apply-patch! fact does, computed against the pre-images
   held while BODY-FN ran: :file's, when the request names one, and every
   path the handler passed to `hold-pre-image!` once it resolved its target.
   The diff rides the failed fact too, because a handler can refuse AFTER
   writing (a raw splice whose journal and rollback both failed): the file
   changed, and the timeline must say so. A raw splice that landed and was
   journaled completes even when its index did not follow (see
   `closing-facts`). An edit that held no pre-image is still attributed,
   without a diff."
  [{:keys [command scope preview? file]} body-fn]
  (let [context (ops/operation-context {:command  command
                                        :scope    scope
                                        :preview? preview?})
        file    (present file)
        planned (files-touched file nil)]
    (if preview?
      (do (ops/emit! [(ops/planned-fact context
                                        {:files   planned
                                         :paths   planned
                                         :summary (str command " planned")})])
          (body-fn))
      (binding [*pre-images* (atom {})]
        (hold-pre-image! file)
        (ops/emit! [(ops/started-fact context {:files planned :paths planned})])
        (let [result  (try
                        (body-fn)
                        (catch Throwable t
                          (ops/emit! (ops/terminal-facts
                                      context
                                      (r/err (or (ex-message t) (str t)))))
                          (throw t)))
              payload (common/result-payload result)
              refused (refusal payload)
              touched (files-touched file payload)
              held    @*pre-images*
              change  (when (seq held)
                        (r/rescue nil (file-diff/transaction-diff held)))]
          (ops/emit! (closing-facts context command payload refused touched change))
          result)))))
