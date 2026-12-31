;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.refactor-queue
  "`refactor-queue`: the top hotspot rows of a scope, each planned through
   `formula` then `action_plan`, plan-only. Nothing is committed or written."
  (:require [clojure.string :as str]
            [hive-dsl.result :as r]
            [hive-carto.cartography.config :as config]
            [hive-carto.cartography.detectors.cache :as detect-cache]
            [hive-carto.cartography.handlers.action :as action]
            [hive-carto.cartography.handlers.common :as common]
            [hive-carto.cartography.handlers.detectors :as detectors]
            [hive-carto.cartography.handlers.formulas :as formulas]
            [hive-spi.log.ports :as log]
            [hive-weave.safe :as safe]))

;; =============================================================================
;; Pure core
;; =============================================================================

(def default-limit
  "Rows planned when the caller names no limit."
  5)

(def max-limit
  "Hard cap on rows planned per call."
  10)

(def default-deadline-ms
  "Wall-clock budget per call when the caller names none."
  60000)

(def max-deadline-ms
  "Hard cap on the wall-clock budget per call."
  110000)

(defn- clamp
  [v default cap]
  (let [n (common/coerce-int v)]
    (if (and n (pos? n)) (min n cap) default)))

(defn clamp-limit
  "Row count for `v`: a positive int or numeric string capped at `max-limit`,
   else `default-limit`."
  [v]
  (clamp v default-limit max-limit))

(defn clamp-deadline
  "Budget in ms for `v`: a positive int or numeric string capped at
   `max-deadline-ms`, else `default-deadline-ms`."
  [v]
  (clamp v default-deadline-ms max-deadline-ms))

(defn- kw-str
  [x]
  (cond (keyword? x) (subs (str x) 1)
        (nil? x)     nil
        :else        (str x)))

(defn formula-request
  "Formula params for hotspot `row` in `scope`: (r/ok {:smell edn-source
   :scope}) when the row's :proposal carries a :formula-smell, else
   (r/err :refactor-queue/no-formula {:worst :refactor :command})."
  [row scope]
  (if-let [smell (get-in row [:proposal :formula-smell])]
    (r/ok {:smell (pr-str smell) :scope scope})
    (r/err :refactor-queue/no-formula
           {:worst    (kw-str (:worst row))
            :refactor (kw-str (get-in row [:proposal :refactor]))
            :command  (get-in row [:proposal :command])})))

(defn plan-request
  "action_plan params from formula `envelope`: (r/ok request) with :scope and
   :verbosity \"summary\" when the envelope is a :preview carrying an
   :action-plan map, else (r/err :refactor-queue/formula-refused
   {:formula-status :formula-error :stage})."
  [envelope scope]
  (let [req (:action-plan envelope)]
    (if (and (= :preview (some-> (:status envelope) name keyword)) (map? req))
      (r/ok (-> req (dissoc :command) (assoc :scope scope :verbosity "summary")))
      (r/err :refactor-queue/formula-refused
             {:formula-status (kw-str (:status envelope))
              :formula-error  (kw-str (:error envelope))
              :stage          (kw-str (:stage envelope))}))))

(defn plan-outcome
  "Queue fields of a decoded action_plan `payload`: :status (its action_plan
   value, else \"error\"), and when present :verdict-id :op-count :law-ok?
   :files-touched :stage-names :law-blocking (a rejection's :blocking)
   :reason :message, plus the cut plan's :low-value? :before :after
   :lifted-lines. A nil payload answers reason \"no-payload\"."
  [payload]
  (if (nil? payload)
    {:status "error" :reason "no-payload"}
    (let [reason   (or (:reason payload) (:error payload))
          blocking (or (:law-blocking payload) (:blocking payload))
          cut-plan (:cut-plan payload)]
      (cond-> (merge {:status (or (some-> (:action_plan payload) str) "error")}
                     (select-keys payload [:verdict-id :op-count :law-ok?
                                           :files-touched :stage-names :message])
                     (select-keys cut-plan [:low-value? :before :after :lifted-lines]))
        (some? blocking) (assoc :law-blocking blocking)
        reason           (assoc :reason (kw-str reason))))))

(def thrown-categories
  "Err categories that record a throw rather than a refusal."
  #{:refactor-queue/port-threw :refactor-queue/detector-threw})

(defn refusal-fields
  "Queue fields of an err Result: :status \"error\" for a category in
   `thrown-categories`, else \"refused\"; :reason its category; :detail the
   rest of its non-nil data, each value a string, number, boolean or the
   pr-str of anything else."
  [res]
  (let [plain  (fn [v] (if (or (string? v) (number? v) (boolean? v)) v (pr-str v)))
        detail (not-empty (into {}
                                (keep (fn [[k v]] (when (some? v) [k (plain v)])))
                                (dissoc res :error)))]
    (cond-> {:status (if (contains? thrown-categories (:error res)) "error" "refused")
             :reason (kw-str (:error res))}
      detail (assoc :detail detail))))

(defn row-base
  "The hotspot fields every queue row carries."
  [row]
  (-> (select-keys row [:qn :file :line :score])
      (assoc :worst (kw-str (:worst row)))))

(defn- warn-thrown!
  "Log err Result `res` with its :class when its category is in
   `thrown-categories`. Returns `res`."
  [row res]
  (when (contains? thrown-categories (:error res))
    (log/warn "refactor-queue:" (:qn row) (:error res) (:class res) (:message res)))
  res)

(defn plan-row
  "Queue row for hotspot `row`: formula through `:formula-fn` (params ->
   envelope map), then action_plan through `:plan-fn` (request -> decoded
   payload map), both in `:scope`. A port throw of any Throwable is an
   \"error\" row, logged with its class; a refusal a \"refused\" row. Never
   throws."
  [row {:keys [scope formula-fn plan-fn]}]
  (let [res (r/let-ok [freq    (formula-request row scope)
                       env     (r/try-effect-throwable* :refactor-queue/port-threw (formula-fn freq))
                       preq    (plan-request env scope)
                       payload (r/try-effect-throwable* :refactor-queue/port-threw (plan-fn preq))]
              (r/ok (assoc (plan-outcome payload)
                           :formula (kw-str (:formula env))
                           :verb (kw-str (:verb preq)))))]
    (merge (row-base row)
           (if (r/err? res) (refusal-fields (warn-thrown! row res)) (:ok res)))))

(defn run-queue
  "Queue rows for `rows`, in order, each with :rank. `:run-fn` (row,
   remaining-ms -> queue row) plans one row; `:clock` answers ms;
   `:cancelled?` (no args, default never) is asked before each row. A row
   reached once the caller has cancelled is not planned: it is \"skipped\"
   with reason \"cancelled\". A row reached once `:deadline-ms` has elapsed is
   \"skipped\" with reason \"deadline\"."
  [rows {:keys [run-fn clock deadline-ms cancelled?]
         :or   {cancelled? (constantly false)}}]
  (let [start (clock)]
    (reduce (fn [acc row]
              (let [remaining (- deadline-ms (- (clock) start))
                    out (cond
                          (cancelled?)
                          (assoc (row-base row) :status "skipped" :reason "cancelled")

                          (pos? remaining)
                          (run-fn row remaining)

                          :else
                          (assoc (row-base row) :status "skipped" :reason "deadline"))]
                (conj acc (assoc out :rank (inc (count acc))))))
            []
            rows)))

(defn select-rows
  "The top `lim` of hotspot `rows` by score; with `plannable?` only the rows
   whose :proposal carries a :formula-smell."
  [rows lim plannable?]
  (:rows (detectors/rank-rows
          (cond->> (vec rows)
            plannable? (filterv #(get-in % [:proposal :formula-smell])))
          0.0 lim :score)))

;; =============================================================================
;; Boundary
;; =============================================================================

(defn- hotspot-rows
  [scope]
  (r/try-effect-throwable* :refactor-queue/detector-threw
    (let [envelope (detect-cache/run-detector-cached :hotspot {:scope scope})]
      (assoc (detectors/rows-in-scope scope (:ok envelope []))
             :partial (boolean (:partial envelope))))))

(defn- plan-port
  [request]
  (common/result-payload (action/handle-action-plan request)))

(defn timed-plan-row
  "`plan-row` of `row` through `ports` ({:scope :formula-fn :plan-fn}) on its
   own thread, waited on for `remaining` ms. Still running then: a \"timeout\"
   row. A Throwable escaping the wait: an \"error\" row, logged with its
   class; an InterruptedException re-asserts the calling thread's interrupt
   flag. Either way the planning thread is cancelled. Never throws."
  [ports row remaining]
  (let [f (future (plan-row row ports))
        v (r/try-effect-throwable* :refactor-queue/port-threw
            (deref f remaining ::timeout))]
    (cond
      (r/err? v)
      (do (future-cancel f)
          (when (= (str InterruptedException) (:class v))
            (.interrupt (Thread/currentThread)))
          (merge (row-base row) (refusal-fields (warn-thrown! row v))))

      (= ::timeout (:ok v))
      (do (future-cancel f)
          (assoc (row-base row) :status "timeout" :reason "deadline"))

      :else
      (:ok v))))

(defn handle-refactor-queue
  "MCP `refactor-queue`: the top `limit` (default 5, max 10) :hotspot rows of
   `scope` by score, each planned through formula then action_plan plan-only.
   `deadline-ms` (default 60000, max 110000) is charged from the start of the
   call, so time the hotspot detector takes is charged against it; the
   detector itself is not preempted. A caller cancellation skips the rows not
   yet planned. `plannable` true keeps only rows carrying a
   formula smell. Answers {:command :scope :limit :deadline-ms :elapsed-ms
   :candidates :count :counts :dropped :partial :rows :notice}, :partial true
   when the detector run was budget-truncated; a row carries :rank :qn
   :file :line :score :worst :status plus :formula :verb :verdict-id :op-count
   :law-ok? :files-touched, or :reason. Writes nothing; never calls
   action_commit."
  [params]
  (let [{:keys [scope limit deadline-ms plannable]} (common/normalize-params params)
        scope' (config/resolve-scope-or-pwd
                (when (string? scope) (not-empty (str/trim scope))))
        lim    (clamp-limit limit)
        budget (clamp-deadline deadline-ms)
        clock  #(System/currentTimeMillis)
        start  (clock)
        found  (hotspot-rows scope')]
    (if (r/err? found)
      (common/error-result "refactor-queue: the hotspot detector failed"
                           (refusal-fields (warn-thrown! {:qn scope'} found)))
      (let [{in-scope :rows dropped :dropped truncated? :partial} (:ok found)
            picked (select-rows in-scope lim (true? (common/coerce-bool plannable)))
            ports  {:scope scope' :formula-fn #'formulas/run-formula :plan-fn plan-port}
            rows   (run-queue picked {:run-fn      (partial timed-plan-row ports)
                                      :clock       clock
                                      :cancelled?  safe/cancelled?
                                      :deadline-ms (- budget (- (clock) start))})]
        (common/text-result
         {:command     "refactor-queue"
          :scope       scope'
          :limit       lim
          :deadline-ms budget
          :elapsed-ms  (- (clock) start)
          :candidates  (count in-scope)
          :count       (count rows)
          :counts      (frequencies (map :status rows))
          :dropped     dropped
          :partial     truncated?
          :rows        rows
          :notice      (str "Plan-only: nothing was written. Commit one row with "
                            "`carto action_commit verdict-id=<id>`.")})))))
