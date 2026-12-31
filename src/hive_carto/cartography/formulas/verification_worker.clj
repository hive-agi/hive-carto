;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.formulas.verification-worker
  "Fresh-JVM worker for formula verification."
  (:require [clojure.edn :as edn]
            [clojure.test :as test]
            [hive-carto.cartography.verify.model-check]
            [hive-carto.cartography.verify.rungs :as rungs])
  (:gen-class))

(def namespace-rungs
  #{:malli :typed :generative :proof :model-check})

(defn- throwable-data
  [^Throwable throwable]
  {:class (.getName (class throwable))
   :message (ex-message throwable)})

(defn load-files!
  "Load materialized files in their declared dependency order."
  [files]
  (mapv (fn [{:keys [ns path]}]
          (try
            (load-file path)
            {:ns ns :path path :status :ok}
            (catch Throwable throwable
              {:ns ns :path path :status :error
               :error (throwable-data throwable)})))
        files))

(defn- loaded-namespaces
  [files load-results]
  (let [loaded (into #{}
                     (keep (fn [{:keys [ns status]}]
                             (when (= :ok status) ns)))
                     load-results)]
    (filterv (fn [{:keys [ns role]}]
               (and (contains? loaded ns) (not= :test role)))
             files)))

(defn run-ladders!
  "Run structural verification over files and namespace rungs over loaded nses."
  [files load-results ladder-opts]
  (let [structural (rungs/run-ladder
                    {:paths (mapv :path files)}
                    {:rungs #{:structural}})
        opts (merge {:rungs namespace-rungs} ladder-opts)
        namespace-reports
        (mapv (fn [{:keys [ns path]}]
                (rungs/run-ladder {:ns (symbol ns) :file path} opts))
              (loaded-namespaces files load-results))]
    (into [structural] namespace-reports)))

(def ^:private test-check-complete
  "The report type clojure.test.check.clojure-test emits when a property ends."
  :clojure.test.check.clojure-test/complete)

(defn record-event
  "Fold one clojure.test report `event` into `state`, keyed by the qualified
   test var `qn` it was reported under. A var is entered on :begin-test-var so
   a var that ran no assertion is still observed; :pass/:fail/:error count
   assertions; a test.check completion adds its real trial count as :cases.
   An event outside any var (qn nil), or of any other type (namespace and
   summary events are reported while an enclosing var may still be current),
   is not attributable and changes nothing."
  [state qn event]
  (let [type (:type event)
        row (get state qn {:pass 0 :fail 0 :error 0 :cases 0})]
    (cond
      (nil? qn) state
      (= :begin-test-var type) (assoc state qn row)
      (contains? #{:pass :fail :error} type) (assoc state qn (update row type inc))
      (= test-check-complete type)
      (assoc state qn
             (update row :cases + (long (or (get-in event [test-check-complete
                                                           :num-tests])
                                            0))))
      :else state)))

(defn var-results
  "Project the recorded `state` to {qualified-test-var -> {:status :assertions
   :cases}}. :status is :error or :fail when any assertion did, :empty when the
   var asserted nothing (a green skip is never :ok), else :ok."
  [state]
  (into (sorted-map)
        (map (fn [[qn {:keys [pass fail error cases]}]]
               (let [assertions (+ pass fail error)]
                 [qn {:status (cond (pos? error) :error
                                    (pos? fail) :fail
                                    (zero? assertions) :empty
                                    :else :ok)
                      :assertions assertions
                      :cases cases}])))
        state))

(defn- current-var-qn
  "Qualified name of the var clojure.test is running now, from the var's own
   metadata (never from a test name the test chose), or nil outside a var."
  []
  (when-let [v (first test/*testing-vars*)]
    (let [{:keys [ns name]} (meta v)]
      (when (and ns name)
        (str (ns-name ns) "/" name)))))

(defn- recording-report
  "A clojure.test report function that records into `state*` then delegates."
  [delegate state*]
  (fn [event]
    (swap! state* record-event (current-var-qn) event)
    (delegate event)))

(defn run-tests!
  "Run every successfully loaded emitted clojure.test namespace. Besides the
   aggregate summary, :var-results records the outcome of each qualified test
   var actually run (see `var-results`); a var that never ran has no entry."
  [files load-results]
  (let [test-files (filterv #(= :test (:role %)) files)
        status-by-ns (into {} (map (juxt :ns :status)) load-results)
        loaded-nses (into []
                          (comp (filter #(= :ok (get status-by-ns (:ns %))))
                                (map (comp symbol :ns)))
                          test-files)
        load-failed? (some #(not= :ok (get status-by-ns (:ns %))) test-files)]
    (if (empty? test-files)
      {:observed? false :test-nses []}
      (let [summary* (atom {:test 0 :pass 0 :fail 0 :error 0})
            state* (atom {})
            output (if (seq loaded-nses)
                     (with-out-str
                       (binding [test/*test-out* *out*
                                 test/report (recording-report test/report
                                                               state*)]
                         (reset! summary* (apply test/run-tests loaded-nses))))
                     "")
            summary @summary*
            failed? (or load-failed?
                        (pos? (long (or (:fail summary) 0)))
                        (pos? (long (or (:error summary) 0))))]
        {:observed? true
         :status (if failed? :fail :ok)
         :test-nses (mapv str loaded-nses)
         :summary (select-keys summary [:test :pass :fail :error])
         :var-results (var-results @state*)
         :output output}))))

(defn run-request!
  "Execute a materialized verification request."
  [{:keys [files ladder-opts classpath-evidence]}]
  (let [load-results (load-files! files)]
    {:load-results load-results
     :ladders (run-ladders! files load-results ladder-opts)
     :tests (run-tests! files load-results)
     :classpath-evidence classpath-evidence}))

(defn -main
  [& [request-path response-path]]
  (try
    (let [request (edn/read-string (slurp request-path))
          response (run-request! request)]
      (spit response-path (pr-str {:ok response})))
    (catch Throwable throwable
      (spit response-path
            (pr-str {:error :formula/verification-worker
                     :detail (throwable-data throwable)}))
      (System/exit 1))))
