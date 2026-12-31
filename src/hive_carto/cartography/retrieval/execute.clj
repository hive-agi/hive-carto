;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.retrieval.execute
  "Boundary layer of the carto retrieval bounded context: run a QueryPlan
   against a vector backend and apply the pure relevance floor.

   DIP: `execute` depends on the IQueryPlanner protocol and an injected
   `search-fn` — never on qwen/ollama/qdrant. `search-fn` is
     (fn [shaped-text {:keys [limit type project-ids exclude-tags]}]) -> hits
   where each hit may carry a :score. Any store or a test double satisfies it."
  (:require [hive-carto.cartography.retrieval.planner :as planner]))

(defn threshold-filter
  "Keep hits whose :score is at least `threshold`. A hit with no :score is
   treated as score 0.0 and dropped by any positive threshold."
  [threshold hits]
  (filter #(>= (double (or (:score %) 0.0)) (double threshold)) hits))

(defn execute
  "Plan `request` via `pl`, fetch (over-fetched) candidates through `search-fn`,
   apply the plan's relevance floor, and trim to top-k.

   Returns {:plan QueryPlan :results [hit ...]}."
  [pl search-fn request]
  (let [{:keys [shaped-text threshold top-k fetch-k] :as p} (planner/plan pl request)
        opts (-> (select-keys request [:type :project-ids :exclude-tags])
                 (assoc :limit fetch-k))
        raw  (search-fn shaped-text opts)]
    {:plan    p
     :results (->> raw
                   (threshold-filter threshold)
                   (take top-k)
                   vec)}))
