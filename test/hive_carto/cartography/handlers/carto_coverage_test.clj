(ns hive-carto.cartography.handlers.carto-coverage-test
  "carto_coverage: the verify-ladder gradient as a read-only MCP verb. The
   pure core takes the coverage fn as an argument, so these tests stub the
   store boundary instead of redefining a concretion."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [clojure.test.check.generators :as gen]
            [hive-carto.cartography.handlers.detectors :as h]
            [hive-test.trifecta :refer [deftrifecta]]))

(defn- stub-coverage
  "Coverage port stub: \"boom\" throws, anything else answers a fixed gradient."
  [scope]
  (if (= scope "boom")
    (throw (ex-info "store unavailable" {}))
    {:scope scope :total 4 :by-rung {1 3 2 1 3 0 5 0}
     :pct {1 75.0 2 25.0 3 0.0 5 0.0} :query "[:find ?rung]" :ladder []}))

(defn outcome
  "Trifecta subject: scope -> [:ok command total] | [:error]."
  [scope]
  (let [{:keys [ok error]} (h/coverage-response scope stub-coverage)]
    (if error [:error] [:ok (:command ok) (:total ok)])))

(deftest coverage-response-shapes-the-gradient
  (let [{:keys [ok]} (h/coverage-response "hive-dsl" stub-coverage)]
    (is (= "carto_coverage" (:command ok)))
    (is (= "hive-dsl" (:scope ok)))
    (is (= {1 3 2 1 3 0 5 0} (:by-rung ok)))
    (is (string? (:query ok)))))

(deftest a-throwing-store-is-an-error-not-an-empty-gradient
  (let [{:keys [ok error]} (h/coverage-response "boom" stub-coverage)]
    (is (nil? ok))
    (is (str/includes? error "store unavailable"))))

(deftest the-verb-is-registered
  (is (fn? @(resolve 'hive-carto.cartography.handlers.detectors/handle-carto-coverage)))
  (is (contains? (deref (requiring-resolve 'hive-carto.cartography.tools/handlers))
                 "carto_coverage")))

(deftrifecta coverage-response-trifecta
  hive-carto.cartography.handlers.carto-coverage-test/outcome
  {:golden-path "test/hive_carto/cartography/handlers/__golden__/carto-coverage.edn"
   :cases {:scope "hive-dsl" :abs "/tmp/x" :boom "boom"}
   :gen (gen/elements ["hive-dsl" "hive-carto" "/tmp/x" "boom"])
   :pred #(or (= [:error] %) (= :ok (first %)))
   :num-tests 30
   :mutations [["store failure read as empty gradient"
                (fn [s] [:ok "carto_coverage" (if (= s "boom") 0 4)])]
               ["every scope fails" (fn [_] [:error])]]})
