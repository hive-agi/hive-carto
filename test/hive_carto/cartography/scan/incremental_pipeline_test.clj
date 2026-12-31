(ns hive-carto.cartography.scan.incremental-pipeline-test
  "Characterization coverage for incremental analysis and reconciliation exits."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.scan :as scan]
            [hive-carto.cartography.scan.ports :as ports]))

(defn- analysis-error-ports [project-dir lsp-data]
  {:scope-resolver-fn (constantly {:project-id "incremental-characterization"
                                   :project-dir project-dir})
   :source-path-sync (reify ports/ISourcePathSync
                       (-sync-source-paths! [_ _ _] {:changed? false}))
   :lsp-data-fn (constantly lsp-data)})

(deftest analysis-error-short-circuits-with-the-original-response
  (let [calls (atom [])
        ports (assoc (analysis-error-ports "/fixture" {:error "analysis failed"})
                     :remap-fn (fn [& args] (swap! calls conj args)))
        result (scan/scan-files! {:scope "/fixture" :files ["/fixture/a.clj"]
                                  :ports ports})]
    (is (= {:snippets 0 :edges 0 :updated-files 0
            :errors ["analysis failed"] :warnings []}
           (dissoc result :timings)))
    (is (nat-int? (get-in result [:timings :analysis-ms])))
    (is (nat-int? (get-in result [:timings :total-ms])))
    (is (empty? @calls) "no discovery or store work follows failed analysis")))

(defn- empty-scan-ports [reconcile-result edge-reconcile-result]
  (assoc (analysis-error-ports "/fixture" {:var-defs [] :call-graph []})
         :remap-fn (fn [_ _ _] identity)
         :call-site-usages-fn (constantly [])
         :dependency-entries-fn (constantly [])
         :register-grammars-fn (constantly nil)
         :snippet-resolver-fn (constantly {})
         :embed-fn (constantly {})
         :edge-writer-fn (fn [edges _]
                           (let [n (count (vec edges))]
                             {:requested n :committed n}))
         :transactor-present-fn (constantly true)
         :reconcile-fn (constantly 0)
         :reconcile-file-snippets-fn (fn [_ _] reconcile-result)
         :retract-node-edges-fn (fn [_ _] edge-reconcile-result)))

(deftest snippet-reconcile-failure-withholds-certification
  (let [result (scan/scan-files!
                {:scope "/fixture" :files [] :reconcile-snippets? true
                 :ports (empty-scan-ports {:reason :locked} nil)})]
    (is (= #{} (:certified-files result)))
    (is (= :locked (:index-reconcile-failed? result)))
    (is (zero? (:retracted result)))))

(deftest failed-incident-edge-retraction-withholds-certification
  (testing "successful snippet retraction followed by failed incident cleanup"
    (let [result (scan/scan-files!
                  {:scope "/fixture" :files [] :reconcile-snippets? true
                   :ports (empty-scan-ports
                           {:retracted 1 :retracted-ids ["old-id"]}
                           {:reason :store-unavailable})})]
      (is (= #{} (:certified-files result)))
      (is (= :store-unavailable (:index-reconcile-failed? result)))
      (is (= 1 (:retracted result))))))
