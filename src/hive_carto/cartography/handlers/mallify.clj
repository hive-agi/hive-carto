;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.mallify
  "MCP handler for the mallify driver: install inferred contracts over a
   scope's abstention queue.

   Preview-first — `apply?` must be asked for explicitly. Targets come from
   the contract-density queue unless `qns` names them; the workload strategy
   is named as data and resolved through the mallify registry, so an
   unregistered strategy is a typed refusal listing what IS registered."
  (:require [clojure.string :as str]
            [hive-carto.candidate.mallify.boundary :as boundary]
            [hive-carto.candidate.mallify.registry :as registry]
            [hive-carto.candidate.contract-density :as density]
            [hive-carto.cartography.handlers.common
             :refer [text-result error-result coerce-int]]
            [hive-carto.cartography.handlers.contract-density :as cd]
            [hive-dsl.result :as r]
            [malli.core :as m]))

(def ^:private default-top 5)

(defn explicit-queue
  "Queue rows for caller-named `qns`, in the order given. Blank entries drop."
  [qns]
  (when (sequential? qns)
    (not-empty
     (into []
           (comp (filter string?)
                 (remove str/blank?)
                 (map (fn [qn] {:density/qn qn :density/contracted? false})))
           qns))))

(defn density-scan
  "The abstention map mallify draws targets from for `params` (queue uncapped,
   scan bounded like contract-density's), or nil when no on-disk root resolves."
  [params]
  (some-> (cd/density-request (assoc params :limit nil))
          density/abstention-map))

(defn resolve-queue
  "The targets to drive, as abstention-queue rows: caller-named `qns` win;
   otherwise the ranked density queue for the scope. nil when neither
   resolves (no qns AND no on-disk source roots)."
  [{:keys [qns] :as params}]
  (or (explicit-queue qns)
      (:density/queue (density-scan params))))

(defn run-params
  "The `boundary/mallify!` request for MCP `params`, or a typed refusal.
   `:strategy` defaults to \"none\" (gate-and-report, invokes nothing).

   `:evidence` selects where contracts come from: \"runtime\" (default) observes
   calls a workload made, \"static\" derives them from source and needs no
   workload at all. Under static the purity gate does not apply, because
   nothing is wrapped or invoked. The static sweep reads the same resolved
   dirs the density scan does.

   `:ctx-fn` / `:plan-fn` are IN-PROCESS seams: an MCP payload is data and
   can never carry them, so a caller that does (a test, the REPL) overrides
   territory resolution; everyone else gets carto's."
  [{:keys [scope top apply? reload? strategy paths ctx-fn plan-fn evidence] :as params}]
  (let [wl      (registry/build (assoc params :strategy (or strategy "none")))
        static? (= "static" (some-> evidence name))]
    (if (r/err? wl)
      wl
      (if-let [[queue scan] (if-let [q (explicit-queue (:qns params))]
                              [q nil]
                              (when-let [s (density-scan params)] [(:density/queue s) s]))]
        (let [{:keys [dirs max-files budget-ms]} (cd/density-request params)]
          (r/ok (cond-> {:scope scope
                         :queue queue
                         :max-files max-files
                         :budget-ms budget-ms
                         :top (or (coerce-int top) default-top)
                         :workload (:ok wl)
                         :apply? (true? apply?)
                         :reload? (not (false? reload?))
                         :dirs dirs
                         :world-hash (str "mallify:" (or scope (first paths)))}
                  static?        (assoc :evidence :static :roots dirs)
                  (ifn? ctx-fn)  (assoc :ctx-fn ctx-fn)
                  (ifn? plan-fn) (assoc :plan-fn plan-fn)
                  (:density/partial? scan)
                  (assoc :density-partial
                         {:coverage (:density/coverage scan)
                          :next (cd/continuation "mallify" params scan)}))))
        (r/err :mallify/unresolvable-targets
               {:scope scope :need "scope with on-disk source roots, paths, or qns"})))))

(defn handle-mallify
  "Drive the contract-derivation loop over a scope's abstention queue.
   Params: scope | paths | qns, top (default 5), strategy (workload name,
   default \"none\"), evidence (\"runtime\" default | \"static\"), apply?
   (default false), reload?, limit.

   evidence \"static\" derives contracts from source instead of observing
   calls: no workload is needed and the purity gate does not apply, so a
   function nothing invokes — and one the runtime path would refuse as
   effectful — can still be given a contract."
  [params]
  (let [req (run-params params)]
    (if (r/err? req)
      (error-result (str "mallify: " (name (:error req)) " "
                         (pr-str (dissoc req :error))))
      (let [request (:ok req)
            report  (boundary/mallify! request)]
        (if (r/err? report)
          ;; The one refusal the driver itself raises: runtime evidence asked
          ;; for in the JVM that serves every agent.
          (error-result (str "mallify: " (name (:error report)) " "
                             (pr-str (dissoc report :error))))
          ;; :apply? is NOT echoed here — the report carries :mallify/apply?, and
          ;; the wire drops namespaces, so echoing both emits a duplicate key.
          (text-result
           (merge {:command "mallify"
                   :scope (:scope request)
                   :strategy (or (:strategy params) "none")
                   :evidence (if (= :static (:evidence request)) "static" "runtime")
                   :strategies (registry/registered)
                   :top (:top request)}
                  report
                  ;; The target queue came from a scan that hit its budget:
                  ;; say so, and name the call over the files it did not read.
                  (when-let [p (:density-partial request)]
                    {:partial? true
                     :coverage (:coverage p)
                     :next (:next p)}))))))))

(m/=> explicit-queue [:=> [:cat :any] [:maybe [:vector :map]]])
(m/=> run-params [:=> [:cat :map] :map])
