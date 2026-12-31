(ns hive-carto.cartography.scan-analysis-failure-trifecta-test
  "Exit-1 sidecar diagnostics must remain actionable after source-only fallback.
   Pure failure projection and a port-stubbed status reader lock the output
   without contacting the live sidecar, index, or memory store."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-carto.cartography.scan :as scan]
            [hive-carto.cartography.catchup-status :as status]
            [hive-carto.runtime.ports :as ports]))

(def ^:private failure
  {:error :analysis/sidecar-dump-failed
   :message "Sidecar analysis failed for demo with exit code 1"
   :exit-code 1
   :log-path "/tmp/demo/dump.log"
   :hint "Inspect dump log"
   :command "do not expose command"
   :var-defs []})

(defn diagnostic-for
  "Single-argument subject: a sidecar failure projected for the demo scope."
  [raw]
  (scan/analysis-failure-diagnostic "demo" raw))

(defn guarded-analysis
  "Subject: the scan's analysis boundary for a project with Clojure sources."
  [raw]
  (scan/analysis-result-or-failure raw true))

(deftrifecta empty-analysis-must-degrade
  hive-carto.cartography.scan-analysis-failure-trifecta-test/guarded-analysis
  {:golden-path "test/golden/cartography/scan-empty-analysis.edn"
   :cases {:exit-one failure
           :empty {:var-defs [] :call-graph [] :ns-graph []}
           :healthy {:var-defs [{:name 'valid}] :call-graph [] :ns-graph []}}
   :gen (gen/return {:var-defs [] :call-graph [] :ns-graph []})
   :pred (fn [result]
           (and (= :analysis/empty-var-defs (:error result))
                (string? (:message result))))
   :property-type :pred
   :num-tests 30
   :mutations [["empty-is-success" (fn [_] {:var-defs [] :call-graph [] :ns-graph []})]
               ["wrong-error" (fn [_] {:error :analysis/unknown :message "unknown"})]]})

(deftrifecta analysis-failure-survives-source-only
  hive-carto.cartography.scan-analysis-failure-trifecta-test/diagnostic-for
  {:golden-path "test/golden/cartography/scan-analysis-failure.edn"
   :cases {:exit-one failure
           :timeout {:error :analysis/resolve-timeout :message "resolution timed out"}}
   :gen (gen/return failure)
   :pred (fn [{:keys [analysis-failure warning]}]
           (and (= 1 (:exit-code analysis-failure))
                (= :analysis/sidecar-dump-failed (:error analysis-failure))
                (str/includes? warning "exit code 1")
                (str/includes? warning "/tmp/demo/dump.log")
                (str/includes? warning "LSP call graph unavailable")
                (str/includes? warning "kondo call edges may still be indexed")
                (not (str/includes? warning "no call-graph edges"))))
   :property-type :pred
   :num-tests 30
   :mutations [["lost-exit" (fn [raw]
                              (let [out (scan/analysis-failure-diagnostic "demo" raw)]
                                (update out :analysis-failure dissoc :exit-code)))]
               ["lost-reason" (fn [raw]
                                (let [out (scan/analysis-failure-diagnostic "demo" raw)]
                                  (assoc out :warning "indexed source-only")))]]})

(deftest status-preserves-structured-sidecar-failure
  (testing "status's snapshot extension preserves the source-only scan diagnostic"
    (ports/with-ports
      {:extension/get (fn [key]
                        (when (= key :carto/scan-state-snapshot)
                          (fn [_] {:status :done :finished-at 42
                                   :result {:files 1 :snippets 2 :edges 0
                                            :degraded :source-only
                                            :analysis-failure (:analysis-failure
                                                               (diagnostic-for failure))
                                            :warnings [(:warning (diagnostic-for failure))]}})))}
      (let [result (:scan-result (#'status/last-scan-info "demo"))]
        (is (= 2 (:snippets result)))
        (is (= :source-only (:degraded result)))
        (is (= 1 (get-in result [:analysis-failure :exit-code])))
        (is (= "/tmp/demo/dump.log" (get-in result [:analysis-failure :log-path])))))))
