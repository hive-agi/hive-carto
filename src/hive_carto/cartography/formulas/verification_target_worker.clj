;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.formulas.verification-target-worker
  "Target-classpath-only loader and clojure.test worker."
  (:require [clojure.edn :as edn]
            [clojure.test :as test])
  (:gen-class))

(defn- throwable-data
  [^Throwable throwable]
  {:class (.getName (class throwable))
   :message (ex-message throwable)})

(defn load-files!
  "Load materialized files in their declared order."
  [files]
  (mapv (fn [{:keys [ns path]}]
          (try
            (load-file path)
            {:ns ns :path path :status :ok}
            (catch Throwable throwable
              {:ns ns :path path :status :error
               :error (throwable-data throwable)})))
        files))

(defn run-tests!
  "Run successfully loaded emitted clojure.test namespaces."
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
            output (if (seq loaded-nses)
                     (with-out-str
                       (reset! summary* (apply test/run-tests loaded-nses)))
                     "")
            summary @summary*
            failed? (or load-failed?
                        (pos? (long (or (:fail summary) 0)))
                        (pos? (long (or (:error summary) 0))))]
        {:observed? true
         :status (if failed? :fail :ok)
         :test-nses (mapv str loaded-nses)
         :summary (select-keys summary [:test :pass :fail :error])
         :output output}))))

(defn run-request!
  "Collect target-only load and test evidence."
  [{:keys [files]}]
  (let [load-results (load-files! files)]
    {:load-results load-results
     :tests (run-tests! files load-results)}))

(defn -main
  [& [request-path response-path]]
  (try
    (let [request (edn/read-string (slurp request-path))]
      (spit response-path (pr-str {:ok (run-request! request)})))
    (catch Throwable throwable
      (spit response-path
            (pr-str {:error :formula/target-worker
                     :detail (throwable-data throwable)}))
      (System/exit 1))))
