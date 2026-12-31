(ns hive-carto.cartography.delete-outcome
  "Whether one memory-store delete-entry! answer is a failure.")

(defn failed?
  "True when RESULT, the answer of a delete-entry! call, reports a failure:
   nil, false, or a map with :success? false or an :error key. True and any
   other map are successes. Pure and total."
  [result]
  (or (nil? result)
      (false? result)
      (and (map? result)
           (or (false? (:success? result))
               (contains? result :error)))))
