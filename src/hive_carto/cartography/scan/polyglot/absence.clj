(ns hive-carto.cartography.scan.polyglot.absence
  "Tell an empty read from a blind one when every provider answers :absent.

   `:absent` claims the scope held no source for the provider. When the leg's
   own walk found source in a language the tier reads (`:source-exts`, stamped
   on the report by the :index action), that claim is false: the analyzer did
   not see the code. Such a scan has looked at nothing it was asked to read,
   and must not finish as an empty success."
  (:require [clojure.string :as str]
            [hive-carto.cartography.scan.polyglot.index :as index]))

(defn blind-absence
  "nil unless every provider row of `report` is :absent while the report
   names source extensions present in the scope. Then
   {:providers [id..] :source-exts [ext..] :message str}. Pure."
  [report]
  (let [rows (index/provider-status-rows report)
        exts (vec (sort (distinct (:source-exts report))))]
    (when (and (seq exts)
               (seq rows)
               (every? #(= :absent (:status %)) rows))
      (let [providers (mapv :provider rows)]
        {:providers   providers
         :source-exts exts
         :message     (str "polyglot provider(s) "
                           (str/join ", " (map #(if % (pr-str %) "<none>") providers))
                           " answered :absent, yet the scope holds ."
                           (str/join ", ." exts)
                           " source: the analyzer did not read it, nothing was"
                           " indexed for those languages")}))))
