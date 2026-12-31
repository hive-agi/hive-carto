;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.polyglot.background
  "`auto`'s polyglot leg, dispatched off the caller's thread.

   Contract: `dispatch-leg!` returns at once with {:strategy :dispatched
   :status \"started\"|\"running\" :scan-id id :scope ..}; the leg runs in the
   background and its report lands in a per-JVM job registry that `status-of`
   (and so `carto status`) reads. One leg per project-id is in flight at a
   time; a second dispatch joins the running one. An :off leg is answered
   inline and never dispatched.

   The registry transitions (`start-job`, `finish-job`, `in-flight`,
   `latest-job`, `job-view`) are pure fns over a {scan-id Job} map; every
   effect of `dispatch-leg!*` comes in through its deps map."
  (:require [hive-carto.cartography.admission :as admission]
            [hive-carto.cartography.config :as carto-config]
            [hive-dsl.result :refer [rescue]]
            [malli.core :as m]
            [hive-carto.cartography.scan.polyglot.absence :as absence]))

;; =============================================================================
;; Pure registry
;; =============================================================================

(def failed-reasons
  "Report :reason values that finish a job as :error."
  #{:leg-failed :lane-full})

(defn start-job
  "Pure. `jobs` with a :running job added and every finished job of the same
   project-id dropped."
  [jobs {:keys [scan-id project-id] :as job}]
  (-> (into {} (remove (fn [[_ j]] (and (= project-id (:project-id j))
                                        (not= :running (:status j)))))
            jobs)
      (assoc scan-id (assoc job :status :running))))

(defn job-outcome
  "Pure. The terminal job status a leg `report` earns: :error when its
   :reason is in `failed-reasons`, when the leg DID index but the scan it
   ran folded its providers to :crashed (`index/aggregate-status`), or when
   every provider answered :absent over source the scope holds
   (`absence/blind-absence`), else :done. Each of those looked at nothing;
   reading it as :done is `could not look` collapsing into `nothing to find`."
  [report]
  (cond
    (contains? failed-reasons (:reason report))           :error
    (= :crashed (get-in report [:report :status]))        :error
    (some-> (:report report) absence/blind-absence)       :error
    :else                                                 :done))

(defn finish-job
  "Pure. `jobs` with job `scan-id` finished at `now-ms` carrying `report`:
   :error when the report's :reason is in `failed-reasons`, else :done. An
   unknown scan-id leaves `jobs` unchanged.

   The verdict is `job-outcome`'s, so a leg whose scan crashed every
   provider also finishes as :error."
  [jobs scan-id report now-ms]
  (if (contains? jobs scan-id)
    (update jobs scan-id assoc
            :status (job-outcome report)
            :report report
            :finished-at now-ms)
    jobs))

(defn in-flight
  "Pure. The running job for `project-id`, or nil."
  [jobs project-id]
  (some (fn [j] (when (and (= project-id (:project-id j)) (= :running (:status j))) j))
        (vals jobs)))

(defn latest-job
  "Pure. The most recently started job whose :project-id or :scope equals
   `scope`, or nil."
  [jobs scope]
  (->> (vals jobs)
       (filter #(or (= scope (:project-id %)) (= scope (:scope %))))
       (sort-by :started-at)
       last))

(defn job-view
  "Pure. A job as the wire sees it at `now-ms`: {:scan-id :scope :status
   :started-at (ISO-8601) :elapsed-ms :report? :note?}. A finished leg whose
   provider was absent carries a :note: nothing was indexed, and when the
   scope held source the provider should have read, which analyzer missed it."
  [{:keys [scan-id scope status started-at finished-at report]} now-ms]
  (let [blind (some-> (:report report) absence/blind-absence)]
    (cond-> {:scan-id    scan-id
             :scope      scope
             :status     (name status)
             :started-at (str (java.time.Instant/ofEpochMilli (long started-at)))
             :elapsed-ms (max 0 (- (long (or finished-at now-ms)) (long started-at)))}
      report (assoc :report report)
      blind  (assoc :note (:message blind))
      (and (nil? blind) (= :absent (get-in report [:report :status])))
      (assoc :note (str "no polyglot provider was available for this scope's languages;"
                        " nothing was indexed (status absent, not a failure)")))))

;; =============================================================================
;; Dispatch
;; =============================================================================

(defn- run-admitted
  "Run `run-leg!` on `params` under `admit!` when given. A refused admission
   is a :lane-full report carrying the refusal text; a throw is :leg-failed."
  [admit! run-leg! params]
  (let [admitted (when admit! (admit! params))]
    (if (:rejected admitted)
      {:strategy :none :reason :lane-full :message (:message admitted)}
      (try
        (run-leg! params)
        (catch Throwable e
          {:strategy :none :reason :leg-failed :message (ex-message e)})
        (finally
          (some-> (:release admitted) (apply [])))))))

(defn dispatch-leg!*
  "Dispatch the polyglot leg for `params` ({:scope :polyglot-mode ..}).

   deps: {:jobs atom :submit! (thunk -> any) :run-leg! (params -> report)
          :now-ms (-> ms) :new-id (-> str) :project-id-of (scope -> pid)
          :admit! (params -> {:release f} | {:rejected r :message s}), optional}"
  [{:keys [jobs submit! run-leg! now-ms new-id project-id-of admit!]} params]
  (if (= :off (:polyglot-mode params))
    {:strategy :off}
    (let [scope (:scope params)
          pid   (project-id-of scope)
          id    (new-id)
          job   {:scan-id id :scope scope :project-id pid :started-at (now-ms)}
          [before _] (swap-vals! jobs (fn [js] (if (in-flight js pid) js (start-job js job))))]
      (if-let [running (in-flight before pid)]
        {:strategy :dispatched
         :status   "running"
         :scan-id  (:scan-id running)
         :scope    scope
         :message  (str "A polyglot leg is already running for " pid
                        ". Use command='status' to follow it.")}
        (do
          (submit! (fn []
                     (let [report (run-admitted admit! run-leg! params)]
                       (swap! jobs finish-job id report (now-ms)))))
          {:strategy :dispatched
           :status   "started"
           :scan-id  id
           :scope    scope
           :message  (str "Polyglot leg dispatched in the background for " pid
                          ". Use command='status' to follow it; its report lands under :polyglot-leg.")})))))

;; =============================================================================
;; Production wiring
;; =============================================================================

(defonce ^:private jobs
  (atom {}))

(defn- project-id-of
  [scope]
  (or (rescue nil (:project-id (carto-config/resolve-scan-scope scope))) scope))

(defn- admit-index!
  "Admit the background leg to the index lane as an occupant, so it is
   counted and named like any other index call."
  [{:keys [scope]}]
  (binding [admission/*admitted* nil]
    (let [a (admission/admit! :index {:command "auto (polyglot leg)" :scope scope})]
      (if (:rejected a)
        (assoc a :message (admission/rejection-message "auto (polyglot leg)" a))
        a))))

(defn dispatch-leg!
  "`dispatch-leg!*` over the JVM job registry, `future-call`, the index lane
   and `run-leg!`. The background thread starts with no inherited admission
   or cancel token: the leg outlives the call that dispatched it."
  [run-leg! params]
  (dispatch-leg!*
   {:jobs          jobs
    :submit!       (fn [thunk]
                     (future-call
                      (fn []
                        (binding [admission/*admitted*     nil
                                  admission/*cancel-token* nil]
                          (thunk)))))
    :run-leg!      run-leg!
    :now-ms        #(System/currentTimeMillis)
    :new-id        #(str (java.util.UUID/randomUUID))
    :project-id-of project-id-of
    :admit!        admit-index!}
   params))

(defn status-of
  "The latest background leg for `scope` (project-id or raw scope) as a
   `job-view`, or nil."
  [scope]
  (when scope
    (some-> (latest-job @jobs scope) (job-view (System/currentTimeMillis)))))

;; =============================================================================
;; Contracts (malli)
;; =============================================================================

(def Job
  [:map
   [:scan-id :string]
   [:scope {:optional true} [:maybe :string]]
   [:project-id {:optional true} [:maybe :string]]
   [:started-at :int]
   [:status {:optional true} [:enum :running :done :error]]])

(m/=> start-job [:=> [:cat [:map-of :string :map] Job] [:map-of :string :map]])
(m/=> finish-job [:=> [:cat [:map-of :string :map] :string :map :int] [:map-of :string :map]])
(m/=> dispatch-leg!* [:=> [:cat :map :map] [:map [:strategy :keyword]]])
