;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.status-view
  "Total, protocol-dispatched rendering of carto scan-state maps into
   public status views. Every renderer is total: nil or missing numeric
   fields never throw."
  (:require [hive-carto.cartography.handlers.status-schema :as ss]
            [malli.core :as m]))

(defn- elapsed-ms
  "Wall-clock elapsed for a state, or nil when :started-at is unknown."
  [{:keys [started-at finished-at]} now-ms]
  (when (number? started-at)
    (- (or finished-at now-ms) started-at)))

(defn idle-message
  "Message for a scope with no scan-state in this process, given TIERS
   {:clojure N :polyglot N} (nil = the read failed). Scan state is
   per-process; the baseline is durable, so a scope with tracked files is
   NOT reported as never scanned. Total.

   An unknown tier is rendered `unknown`, never 0: `1 Clojure file(s), 0
   foreign` would claim the foreign tier was read and found empty when it was
   never read at all. Only when BOTH are known and zero is the scope called
   never-indexed."
  [{:keys [clojure polyglot]}]
  (let [n      (fn [x] (if (integer? x) x 0))
        count  (fn [x] (if (integer? x) (str x) "unknown"))]
    (cond
      (pos? (+ (n clojure) (n polyglot)))
      (str "No scan in THIS process. The index still holds a baseline for this "
           "scope: " (count clojure) " Clojure file(s), " (count polyglot)
           " foreign. Scan state is per-process; the baseline is durable.")

      (or (nil? clojure) (nil? polyglot))
      "No scan in this process, and the baseline could not be read (see :tiers)."

      :else
      "No scan has been run for this scope.")))

(defn- status-name
  "Public status string; \"unknown\" when :status is absent."
  [state]
  (if-let [s (:status state)] (name s) "unknown"))

(defn- base-view
  "Fields common to every status variant. Nilable numerics are omitted,
   never coerced."
  [project-id state elapsed]
  (cond-> {:scope  project-id
           :status (status-name state)}
    (number? elapsed) (assoc :elapsed-ms elapsed)
    (:scan-id state)  (assoc :scan-id (:scan-id state))
    (:project-dir state) (assoc :project-dir (:project-dir state))
    (number? (:queued-at state))
    (assoc :queued-at (:queued-at state))
    (number? (:queue-position state))
    (assoc :queue-position (:queue-position state))
    (number? (:queue-total state))
    (assoc :queue-total (:queue-total state))
    (number? (:worker-seen-at state))
    (assoc :worker-seen-at (:worker-seen-at state))
    (number? (:cancelled-at state))
    (assoc :cancelled-at (:cancelled-at state))
    (:result state)   (assoc :result (:result state))
    (:error state)    (assoc :error (:error state))))

(defn- done-message
  "Completion summary; the duration clause is dropped when elapsed is
   unknown rather than dividing nil."
  [result elapsed]
  (str "Scan complete: " (:snippets result)
       " forms, " (:files result) " files, "
       (:edges result) " edges"
       (when (number? elapsed) (str " in " (quot elapsed 1000) "s"))))

(defn- interrupted-message
  "Message for a scan whose process ended before it finished. Names what is
   known (start) and what is not (duration, progress)."
  [{:keys [started-at]}]
  (str "A scan was running when the process ended"
       (when (number? started-at)
         (str " (started at epoch-ms " started-at ")"))
       " and never completed. Its duration is unknown — no end time was ever"
       " recorded. The index for this scope may be partial; re-run `carto scan`."))

(defprotocol IStatusView
  "Render a scan-state variant into a public status map. Total by contract."
  (render-status [this]))

(defrecord RunningView [project-id state elapsed progress derived]
  IStatusView
  (render-status [_]
    ;; CARTO-SCAN-PHASE-STUCK-QUEUED. A claimed scan is past its queue: the
    ;; queue position/total it was dispatched with are history, and its
    ;; :queue-timeout-ms (a CLAIM deadline, already met) does not bound how
    ;; long the scan may run. What still governs a running scan is worker
    ;; SILENCE (`worker-liveness/worker-dead?`, enforced by status and
    ;; scan-in-flight?), so that is what is reported, under its own name.
    (let [now     (when (number? elapsed)
                    (some-> (:started-at state) (+ elapsed)))
          seen-at (:worker-seen-at state)
          timeout (:queue-timeout-ms state)
          silent  (when (and (number? now) (number? seen-at))
                    (max 0 (- now seen-at)))]
      (cond-> (dissoc (base-view project-id state elapsed)
                      :queue-position :queue-total :queued-at)
        progress (merge (select-keys progress [:files-seen :files-total :phase]))
        derived  (merge (dissoc derived :queue-position :queue-total))
        (number? silent)  (assoc :worker-silent-ms silent)
        (and (number? silent) (number? timeout))
        (assoc :worker-silence-timeout-ms timeout
               :worker-stalled? (>= silent timeout))))))

(defrecord DoneView [project-id state elapsed]
  IStatusView
  (render-status [_]
    (assoc (base-view project-id state elapsed)
           :message (done-message (:result state) elapsed))))

(defrecord InterruptedView [project-id state]
  IStatusView
  (render-status [_]
    (cond-> (assoc (base-view project-id state nil)
                   :message (interrupted-message state))
      (number? (:started-at state))
      (assoc :started-at (:started-at state))

      (number? (:interrupted-at state))
      (assoc :detected-at (:interrupted-at state)))))

(defrecord QueuedView [project-id state queue-age]
  IStatusView
  (render-status [_]
    ;; `:worker-silent-ms` is the discriminator a wedged scan needs. A queue
    ;; legitimately waits behind a long scope, so AGE alone cannot tell "a
    ;; worker is chewing through the queue" from "a worker acknowledged once
    ;; and died" — scan-state/queue-stale? deliberately refuses to time out a
    ;; worker-owned queue for that reason. What separates the two is how long
    ;; the worker has been SILENT, and nothing reported it.
    (let [queued-at (or (:queued-at state) (:scheduled-at state))
          timeout   (:queue-timeout-ms state)
          seen-at   (:worker-seen-at state)
          silent    (when (and (number? seen-at) (number? queued-at)
                               (number? queue-age))
                      (max 0 (- (+ queued-at queue-age) seen-at)))]
      (cond-> (base-view project-id state nil)
        (number? queued-at)    (assoc :queued-at queued-at)
        (number? queue-age)    (assoc :queue-age-ms queue-age)
        (number? timeout)      (assoc :queue-timeout-ms timeout)
        (number? seen-at)      (assoc :worker-seen-at seen-at)
        (number? silent)       (assoc :worker-silent-ms silent)
        (and (number? silent) (number? timeout))
        (assoc :worker-stalled? (>= silent timeout))
        (and (number? queued-at) (number? timeout))
        (assoc :queue-deadline-at (+ queued-at timeout)
               :queue-stale? (>= queue-age timeout))))))

(defrecord GenericView [project-id state elapsed]
  IStatusView
  (render-status [_]
    (base-view project-id state elapsed)))

(defn state->view
  "Coerce a raw scan-state map into a total IStatusView. Impure inputs
   (live progress, wall clock) are injected via opts so rendering stays
   pure. opts: {:now-ms long?, :progress map?, :derived-progress map?}.
   `:interrupted` carries no elapsed — its end time was never recorded.
   Unknown or nil :status falls through to GenericView (LSP default)."
  ([project-id state] (state->view project-id state nil))
  ([project-id state {:keys [now-ms progress derived-progress]}]
   (let [now (or now-ms (System/currentTimeMillis))
         el  (elapsed-ms state now)]
     (case (:status state)
       (:queued :scheduled)
       (->QueuedView project-id state
                     (when-let [queued-at (or (:queued-at state)
                                              (:scheduled-at state))]
                       (max 0 (- now queued-at))))
       :running     (->RunningView project-id state el progress derived-progress)
       :done        (->DoneView project-id state el)
       :interrupted (->InterruptedView project-id state)
       (->GenericView project-id state el)))))

(defn render
  "Total render of a scan-state map to a public status view. Never throws
   on nil or missing numeric fields."
  ([project-id state] (render project-id state nil))
  ([project-id state opts]
   (render-status (state->view project-id state opts))))

(defn render-fanned-out
  "Pure fold of a workspace fan-out: child-views -> counts summary,
   aggregate file progress, elapsed, and a one-line roll-up message.
   Total on unaligned :children/:child-views. See status-schema for the
   value objects."
  [{:keys [project-id children child-views scheduled-at now-ms]}]
  (let [by-status   (reduce (fn [m {:keys [status]}]
                              (update m (keyword status) (fnil inc 0)))
                            {} child-views)
        n           (count children)
        done        (get by-status :done 0)
        running     (get by-status :running 0)
        scheduled   (get by-status :scheduled 0)
        errored     (get by-status :error 0)
        files-seen  (reduce + 0 (keep :files-seen child-views))
        files-total (reduce + 0 (keep :files-total child-views))
        elapsed     (when scheduled-at (- now-ms scheduled-at))
        msg         (cond-> (format "fanned-out: %d/%d done, %d running, %d scheduled"
                                    done n running scheduled)
                      (pos? errored) (str (format ", %d error" errored)))]
    (cond-> {:scope            project-id
             :status           "fanned-out"
             :children-total   n
             :children-summary by-status
             :children         child-views
             :message          msg}
      elapsed            (assoc :elapsed-ms elapsed)
      (pos? files-total) (assoc :files-seen   files-seen
                                :files-total  files-total
                                :progress-pct (long (* 100.0
                                                       (/ (double files-seen)
                                                          files-total)))))))

(m/=> render-fanned-out [:=> [:cat ss/FannedOutInput] ss/FannedOutView])
