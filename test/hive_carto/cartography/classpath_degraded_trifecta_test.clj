(ns hive-carto.cartography.classpath-degraded-trifecta-test
  "A partial classpath scan must disclose incomplete dependency answers."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-carto.cartography.scan :as scan]
            [hive-carto.cartography.staleness :as staleness]
            [hive-carto.cartography.handlers.scope-hint :as hint]))

(defn project-note
  "Project a successful analysis and its sidecar metadata to a scan diagnostic."
  [{:keys [analysis metadata]}]
  (scan/classpath-degradation analysis metadata))

(def ^:private partial
  {:analysis {:var-defs [{:name 'project-var}]
              :call-graph [{:caller-fn 'f}] :ns-graph []}
   :metadata {:degraded :classpath-unavailable
              :log-path "/tmp/dump.classpath.log"
              :warning "dependency definitions missing"}})

(deftrifecta classpath-degradation-is-not-source-only
  hive-carto.cartography.classpath-degraded-trifecta-test/project-note
  {:golden-path "test/golden/cartography/classpath-degraded.edn"
   :cases {:partial partial
           :direct (assoc-in partial [:analysis :degraded] :classpath-unavailable)
           :healthy (assoc partial :metadata nil)
           :failed (assoc-in partial [:analysis :error] :analysis/failed)}
   :gen (gen/return partial)
   :pred (fn [note]
           (and (= :classpath-unavailable (:degraded note))
                (= ["dependency definitions missing"] (:warnings note))))
   :property-type :pred
   :num-tests 30
   :mutations [["lost-reason" (fn [_] {:warnings ["dependency definitions missing"]})]
               ["source-only" (fn [_] {:degraded :source-only
                                         :warnings ["dependency definitions missing"]})]]})

(defn answer-note
  "A query envelope over a scan-health snapshot; source may contain hits."
  [{:keys [hit-count degraded warnings]}]
  (hint/scope-report {:scope "demo" :scope-source :explicit
                      :hit-count hit-count :indexed? true :index-probe :edges
                      :degraded? (boolean degraded) :degraded degraded
                      :warnings warnings}))

(deftrifecta incomplete-negative-is-never-authoritative
  hive-carto.cartography.classpath-degraded-trifecta-test/answer-note
  {:golden-path "test/golden/cartography/classpath-answer.edn"
   :cases {:missing-dependency {:hit-count 0 :degraded :classpath-unavailable
                                :warnings ["dependency definitions missing"]}
           :project-hit {:hit-count 1 :degraded :classpath-unavailable
                         :warnings ["dependency definitions missing"]}
           :complete {:hit-count 0}}
   :gen (gen/return {:hit-count 0 :degraded :classpath-unavailable
                     :warnings ["dependency definitions missing"]})
   :pred (fn [answer]
           (and (= :classpath-unavailable (get-in answer [:index :degraded]))
                (some? (:hint answer))
                (= ["dependency definitions missing"] (:warnings answer))))
   :property-type :pred
   :num-tests 30
   :mutations [["authoritative-empty" (fn [_] {:scope-source :explicit
                                                   :index {:indexed? true}})]
               ["wrong-blindness" (fn [_] (hint/scope-report
                                              {:hit-count 0 :scope "demo"
                                               :degraded? true :degraded :source-only}))]]})

(deftest scan-health-survives-to-the-query-probe
  (testing "a full partial scan has edges yet names the missing dependency tier"
    (let [health (staleness/-index-health
                  (staleness/->ScanStateIndexProbe
                   (constantly {:status :done :finished-at 42
                                :result {:snippets 2 :call-edges 3
                                         :degraded :classpath-unavailable
                                         :log-path "/tmp/dump.classpath.log"
                                         :warnings ["dependency definitions missing"]}}))
                  "demo")]
      (is (= :classpath-unavailable (:degraded health)))
      (is (= ["dependency definitions missing"] (:warnings health)))
      (is (= 3 (:call-edges health)))
      (is (= "/tmp/dump.classpath.log" (:log-path health))))))
