;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.formulas.verification-worker-test
  "Per-test-var observation in the fresh verification worker: the pure
   projection `var-results` under a trifecta (golden + property + mutation),
   the event fold, and one real clojure.test run proving the recorded results
   are qualified by var metadata and carry real test.check trial counts."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-carto.cartography.formulas.verification-worker :as worker]
            [hive-test.trifecta :as trifecta])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(def ^:private row-gen
  (gen/fmap (fn [[pass fail error cases]]
              {:pass pass :fail fail :error error :cases cases})
            (gen/tuple (gen/choose 0 3) (gen/choose 0 2)
                       (gen/choose 0 2) (gen/choose 0 300))))

(trifecta/deftrifecta var-result-projection
  hive-carto.cartography.formulas.verification-worker/var-results
  {:golden-path "test/golden/verification-worker-var-results.edn"
   :cases       {:green        {"a.t/ok-var" {:pass 2 :fail 0 :error 0 :cases 0}}
                 :green-skip   {"a.t/empty-var" {:pass 0 :fail 0 :error 0 :cases 0}}
                 :failed       {"a.t/bad-var" {:pass 1 :fail 1 :error 0 :cases 0}}
                 :errored      {"a.t/err-var" {:pass 1 :fail 1 :error 1 :cases 0}}
                 :property     {"a.t/spec" {:pass 1 :fail 0 :error 0 :cases 199}}
                 :none         {}}
   :gen         (gen/map (gen/elements ["a.t/x" "a.t/y" "b.t/z"]) row-gen)
   :pred        (fn [results]
                  (every? (fn [[qn {:keys [status assertions cases]}]]
                            (and (string? qn)
                                 (contains? #{:ok :fail :error :empty} status)
                                 (nat-int? assertions)
                                 (nat-int? cases)
                                 (= (zero? assertions) (= :empty status))))
                          results))
   :num-tests   100
   :mutations   [[:empty-is-green
                  (fn [state]
                    (into {} (map (fn [[qn {:keys [pass fail error cases]}]]
                                    [qn {:status (cond (pos? error) :error
                                                       (pos? fail) :fail
                                                       :else :ok)
                                         :assertions (+ pass fail error)
                                         :cases cases}]))
                          state))]
                 [:error-is-fail
                  (fn [state]
                    (into {} (map (fn [[qn {:keys [pass fail error cases]}]]
                                    [qn {:status (cond (pos? (+ fail error)) :fail
                                                       (zero? (+ pass fail error)) :empty
                                                       :else :ok)
                                         :assertions (+ pass fail error)
                                         :cases cases}]))
                          state))]
                 [:forget-cases
                  (fn [state]
                    (into {} (map (fn [[qn {:keys [pass fail error]}]]
                                    [qn {:status (cond (pos? error) :error
                                                       (pos? fail) :fail
                                                       (zero? (+ pass fail error)) :empty
                                                       :else :ok)
                                         :assertions (+ pass fail error)
                                         :cases 0}]))
                          state))]]})

(deftest record-event-attributes-only-to-a-named-var
  (testing "begin-test-var enters the var with no assertions"
    (is (= {"a/t" {:pass 0 :fail 0 :error 0 :cases 0}}
           (worker/record-event {} "a/t" {:type :begin-test-var}))))
  (testing "assertions are counted per var"
    (is (= {"a/t" {:pass 1 :fail 1 :error 1 :cases 0}}
           (reduce #(worker/record-event %1 "a/t" {:type %2})
                   {} [:pass :fail :error]))))
  (testing "a test.check completion adds its trial count"
    (is (= 200
           (get-in (worker/record-event
                    {} "a/spec"
                    {:type :clojure.test.check.clojure-test/complete
                     :clojure.test.check.clojure-test/complete {:num-tests 200}})
                   ["a/spec" :cases]))))
  (testing "an event outside any var is not attributable"
    (is (= {} (worker/record-event {} nil {:type :pass})))))

(defn- delete-tree!
  [^java.nio.file.Path dir]
  (doseq [f (reverse (file-seq (.toFile dir)))]
    (.delete ^java.io.File f)))

(deftest run-tests-records-qualified-per-var-results
  (let [id (str/replace (str (random-uuid)) "-" "")
        ns-name (str "worker.pervar" id)
        root (Files/createTempDirectory "pervar" (make-array FileAttribute 0))
        path (str (io/file (str root) "pervar_test.clj"))
        source (str "(ns " ns-name "\n"
                    "  (:require [clojure.test :refer [deftest is]]\n"
                    "            [clojure.test.check.clojure-test :refer [defspec]]\n"
                    "            [clojure.test.check.generators :as gen]\n"
                    "            [clojure.test.check.properties :as prop]))\n"
                    "(deftest passes (is (= 1 1)) (is true))\n"
                    "(deftest asserts-nothing (+ 1 1))\n"
                    "(deftest fails (is (= 1 2)))\n"
                    "(defspec spec-fifty 50\n"
                    "  (prop/for-all [n gen/nat] (>= n 0)))\n")]
    (try
      (spit path source)
      (let [files [{:ns ns-name :path path :role :test}]
            loaded (worker/load-files! files)
            tests (worker/run-tests! files loaded)
            results (:var-results tests)
            at (fn [v] (get results (str ns-name "/" v)))]
        (is (= [:ok] (mapv :status loaded)))
        (is (= :fail (:status tests)))
        (is (= #{"passes" "asserts-nothing" "fails" "spec-fifty"}
               (into #{} (map #(second (str/split % #"/"))) (keys results))))
        (is (= {:status :ok :assertions 2 :cases 0} (at "passes")))
        (testing "a green skip is :empty, never :ok"
          (is (= :empty (:status (at "asserts-nothing")))))
        (is (= :fail (:status (at "fails"))))
        (testing "the real trial count is recorded, not a planned one"
          (is (= {:status :ok :assertions 1 :cases 50} (at "spec-fifty"))))
        (testing "a var that never ran has no entry"
          (is (nil? (at "never-defined")))))
      (finally
        (when (find-ns (symbol ns-name))
          (remove-ns (symbol ns-name)))
        (delete-tree! root)))))
