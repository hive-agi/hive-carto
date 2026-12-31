;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.handlers.test-ops-serving-guard-test
  "Contract of the serving-JVM refusal on `carto run-tests`.

   A hot test run inside the JVM serving hive-mcp resets the registries that
   JVM is serving from — the 2026-07-26 incident emptied the live tool
   registry mid-session. The guard must refuse there, must NOT boot anything
   while deciding, and must leave this JVM's classloader untouched when it
   refuses (an earlier bug report)."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest testing is]]
            [clojure.data.json :as json]
            [hive-carto.cartography.handlers.test-ops :as ops]))

(defn- parse [r]
  (when-let [t (:text r)] (try (json/read-str t :key-fn keyword) (catch Exception _ nil))))

(defn- refusal-text
  "The error string a refusal carries, whatever envelope shape it uses."
  [r]
  (or (:text r) (:error (parse r)) ""))

(deftest serving-probe-never-loads-the-server
  (testing "the probe answers without hive-mcp.server.core being loaded"
    (is (false? (ops/serving-jvm?))
        "a test JVM carries hive-mcp on the classpath but must not be serving")
    (is (nil? (find-ns 'hive-mcp.server.core))
        "asking the question must not LOAD the server ns — that would boot a
         second system against the live stores")))

(deftest a-serving-jvm-runs-tests-in-a-worker-never-in-itself
  ;; The guard is only observable here by simulating a serving JVM, since this
  ;; JVM is deliberately not one. with-redefs on our OWN pure probe is legal:
  ;; it is the seam, not a concretion reached around.
  (testing "a namespace run goes to a worker JVM and this JVM's classloader is untouched"
    (let [asked (atom nil)]
      (with-redefs [ops/serving-jvm? (constantly true)
                    hive-carto.cartography.worker-jvm/eval-in!
                    (fn [project-dir form opts]
                      (reset! asked {:project-dir project-dir :form form :opts opts})
                      {:value {:results [{:namespace "some.thing-test"
                                          :summary {:test 2 :pass 3 :fail 0 :error 0}}]
                               :report "Ran 2 tests"}})]
        (let [before @ops/added-urls
              r      (ops/handle-run-tests {:namespace "some.thing-test"
                                            :scope "hive-carto"})
              body   (parse r)]
          (is (= "worker-jvm" (:ran-in body)))
          (is (true? (:passed? body)))
          (is (= {:test 2 :pass 3 :fail 0 :error 0} (:summary body)))
          (is (= (ops/worker-test-form '[some.thing-test]) (:form @asked)))
          (is (= before @ops/added-urls)
              "nothing may be addURL'd into the serving JVM")))))

  (testing "a worker that cannot start explains itself and names the manual fix"
    (with-redefs [ops/serving-jvm? (constantly true)
                  hive-carto.cartography.worker-jvm/eval-in!
                  (fn [& _] (throw (ex-info "carto worker JVM did not start"
                                            {:tag :carto/worker-start-failed})))]
      (let [txt (refusal-text (ops/handle-run-tests {:dir "test" :scope "hive-carto"}))]
        (is (str/includes? txt "did not start"))
        (is (str/includes? txt "-M:test-unit"))))))

(deftest the-worker-form-runs-namespaces-and-reports-as-data
  (testing "evaluated here, the form a worker receives runs a real test ns"
    (let [{:keys [results report]} (eval (ops/worker-test-form
                                          '[hive-carto.cartography.coalesce-test]))]
      (is (= "hive-carto.cartography.coalesce-test" (:namespace (first results))))
      (is (pos? (get-in (first results) [:summary :test])))
      (is (zero? (get-in (first results) [:summary :fail])))
      (is (string? report))))
  (testing "a namespace that cannot load is an :error row, not a thrown run"
    (let [{:keys [results]} (eval (ops/worker-test-form '[no.such.ns-xyz-test]))]
      (is (:error (first results))))))

(deftest preview-and-explicit-opt-in-are-exempt
  (testing "preview? injects and lists without running a fixture, so it stays allowed"
    (with-redefs [ops/serving-jvm? (constantly true)]
      (let [r (ops/handle-run-tests {:namespace "some.thing-test"
                                     :scope "hive-carto" :preview? true})]
        (is (not (str/includes? (refusal-text r) "REFUSED"))))))

  (testing ":allow-serving-jvm is the deliberate override"
    (with-redefs [ops/serving-jvm? (constantly true)]
      (let [r (ops/handle-run-tests {:namespace "no.such.ns-xyz-test"
                                     :scope "hive-carto"
                                     :allow-serving-jvm true})]
        (is (not (str/includes? (refusal-text r) "REFUSED")))))))

(deftest a-non-serving-jvm-is-unaffected
  (testing "the ordinary missing-args error still wins outside a serving JVM"
    (let [txt (refusal-text (ops/handle-run-tests {:scope "hive-carto"}))]
      (is (str/includes? txt "provide :namespace"))
      (is (not (str/includes? txt "REFUSED"))))))
