;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.artisan.carto.read.recall-scope-trifecta-test
  (:require [hive-test.trifecta :refer [deftrifecta]]
            [clojure.test.check.generators :as gen]
            [hive-carto.artisan.carto.read.resolve :as resolve]
            [hive-carto.artisan.carto.read.edge-helpers :as edges]
            [hive-carto.artisan.carto.read.neighbors :as neighbors]))

(def ^:private qn "demo.protocol/connected?")
(def ^:private entries
  {"alpha" {:id "a1" :project-id "alpha" :tags ["carto" "ns:demo.protocol" "qn:demo.protocol/connected?"]}
   "beta" {:id "b1" :project-id "beta" :tags ["carto" "ns:demo.protocol" "qn:demo.protocol/connected?"]}})

(defn scoped-answer
  "Exercise the two-scope snippet and neighbor ports without a live store."
  [scope]
  (with-redefs [resolve/resolve-scope (fn [s] {:pid s :scopes [s]})
                resolve/canonical-pid identity
                resolve/query-memory (fn [_ s & _] (if s
                                                      (if-let [e (get entries s)] [e] [])
                                                      (vals entries)))
                resolve/get-entry (fn [id] (some #(when (= id (:id %)) %) (vals entries)))
                resolve/snippet->location (fn [_ _] nil)]
    (let [resolved (resolve/resolve-qn-uncached qn scope)]
      {:requested-scope scope
       :entry-id (:entry-id resolved)
       :resolved-scope (get-in resolved [:snippet :project-id])
       :neighbor (when resolved
                   (neighbors/neighbor-rows
                    :out {:qn qn :scope scope}
                    (fn [_ _] resolved)
                    {:edges-from (fn [ids _]
                                   {(first ids) [{:kg-edge/from (first ids)
                                                  :kg-edge/to "orphan"
                                                  :kg-edge/relation :depends-on
                                                  :kg-edge/confidence 0.9}]})
                     :prefetch (fn [_] {})
                     :edge->row (fn [id conf pid] (edges/entry->row nil id conf pid))}))})))

(def ^:private orphan [{:qn "orphan" :id "orphan" :file nil :line nil
                        :confidence 0.9 :missing-entry? true}])

(deftrifecta scope-bound-recall
  scoped-answer
  {:golden-path "test/golden/artisan/carto/read/recall-scope.edn"
   :cases {:alpha ["alpha"] :beta ["beta"] :absent ["gamma"]
           :global [nil] :all ["all"]}
   :gen (gen/vector (gen/elements ["alpha" "beta" "gamma" nil "all"]) 1 1)
   :apply? true
   :pred (fn [{:keys [requested-scope entry-id resolved-scope neighbor]}]
           (and (= (case requested-scope
                     "alpha" "a1"
                     "beta" "b1"
                     "gamma" nil
                     nil "a1"
                     "all" "a1") entry-id)
                (or (nil? entry-id)
                    (= resolved-scope (if (contains? #{"alpha" "beta"} requested-scope)
                                        requested-scope "alpha")))
                (= (when entry-id orphan) neighbor)))
   :num-tests 30
   :mutations [["cross-scope-fallback" (fn [_] {:entry-id "b1" :resolved-scope "beta" :neighbor orphan})]
               ["drop-missing-edge" (fn [_] {:entry-id "a1" :resolved-scope "alpha" :neighbor []})]]})
