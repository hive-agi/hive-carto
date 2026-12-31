;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.delete-reindex-projection-test
  "Trifecta for delete-file's `:reindex` block.

   delete-file used to answer `:reindexed? (boolean (:indexed? leg))`, so a leg
   that said it indexed while its report FAILED read as a successful reindex.
   The block now takes its verdict from foreign-ops/reindex-answer, the same
   projection every other foreign write verb uses."
  (:require [clojure.test :refer [is]]
            [clojure.test.check.generators :as gen]
            [hive-carto.cartography.handlers.form-ops :as form-ops]
            [hive-test.trifecta :refer [deftrifecta]]))

(def gen-leg
  (gen/one-of
   [(gen/return nil)
    (gen/hash-map :strategy (gen/elements [:native :cbm])
                  :indexed? gen/boolean
                  :report   (gen/hash-map :status (gen/elements [:ok :error :degraded])
                                          :files  gen/nat))]))

(deftrifecta delete-reindex-verdict-follows-the-report
  hive-carto.cartography.handlers.form-ops/delete-reindex-projection
  {:golden-path   "test/golden/handlers/delete-reindex-projection.edn"
   :cases         {:indexed-ok     {:strategy :native :indexed? true
                                    :report {:status :ok :files 3 :forms 9}}
                   :indexed-failed {:strategy :native :indexed? true
                                    :report {:status :error :files 0}}
                   :not-indexed    {:strategy :native :indexed? false :reason "no engine"}
                   :no-leg         nil}
   :gen           gen-leg
   :pred          (fn [out]
                    (and (map? out)
                         (boolean? (:reindexed? out))
                         (= (:reindexed? out) (not (contains? out :reindex-error)))))
   :num-tests     100
   :mutations     [["indexed-flag-only" (fn [leg] {:reindexed? (boolean (:indexed? leg))})]
                   ["constant-true"     (fn [_] {:reindexed? true})]]
   :assert        (fn []
                    (is (true? (:reindexed? (form-ops/delete-reindex-projection
                                             {:indexed? true :report {:status :ok :files 1}}))))
                    (let [out (form-ops/delete-reindex-projection
                               {:indexed? true :report {:status :error :files 0}})]
                      (is (false? (:reindexed? out))
                          "a failed report is not a reindex, whatever :indexed? says")
                      (is (string? (:reindex-error out)))
                      (is (= :error (:status out)) "the report's status is carried")))})
