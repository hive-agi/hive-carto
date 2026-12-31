;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.detectors.coverage-test
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.detectors.core :as detectors]
            [hive-carto.cartography.detectors.coverage :as sut]
            [hive-carto.cartography.handlers.common :as common]
            [hive-carto.cartography.handlers.detectors :as handler]
            [hive-carto.cartography.scan.tags :as tags]
            [hive-carto.cartography.vectordb-facade :as facade]
            [hive-carto.runtime.ports :as ports]
            [hive-spi.memory.stub :as stub])
  (:import (java.nio.file Files)
           (java.nio.file.attribute FileAttribute)))

(deftest coverage-counts-distinct-source-paths
  (testing "duplicate and out-of-scope indexed paths cannot fill gaps"
    (is (= {:indexed 2 :expected 4 :ratio 0.5 :partial? true}
           (sut/coverage ["a.clj" "a.clj" "b.clj" "deleted.clj" "test/t.clj"]
                         ["a.clj" "b.clj" "c.cljc" "d.cljs" "d.cljs"]
                         sut/default-threshold)))))

(deftest coverage-threshold-is-strict
  (let [files (vec (range 10))]
    (is (= {:indexed 9 :expected 10 :ratio 0.9 :partial? false}
           (sut/coverage (pop files) files sut/default-threshold)))
    (is (true? (:partial? (sut/coverage (pop files) files 0.95))))
    (is (false? (:partial? (sut/coverage files files sut/default-threshold))))))

(deftest empty-coverage
  (is (= {:indexed 0 :expected 3 :ratio 0.0 :partial? true}
         (sut/coverage [] ["a.clj" "b.clj" "c.clj"] sut/default-threshold)))
  (is (= {:indexed 0 :expected 0 :ratio 1.0 :partial? false}
         (sut/coverage ["stale.clj"] [] sut/default-threshold))))

(deftest cached-detector-reports-current-index-coverage
  (let [root (.getCanonicalFile (.toFile (Files/createTempDirectory "carto-coverage" (make-array FileAttribute 0))))
        scope (.getPath root)
        store (stub/create-store)
        detector :coverage-test-empty
        runs (atom 0)
        delay-read? (atom false)
        allow-reads (promise)]
    (try
      (spit (io/file root "deps.edn") "{:paths [\"lib\"], :aliases {:test {:extra-paths [\"test\"]}}}")
      (doseq [path ["lib/a.clj" "lib/b.cljc" "lib/data.edn" "test/example_test.clj"]
              :let [file (io/file root path)]]
        (io/make-parents file)
        (spit file ""))
      (detectors/register! detector {:run-fn (fn [_] (swap! runs inc) [])})
      (ports/with-ports {:memory/store (fn [_]
                                        (when @delay-read?
                                          (deref allow-reads 15000 nil))
                                        store)}
        (binding [sut/*wait-ms* 15000]
          (let [index! (fn [path]
                         (facade/index-memory-entry!
                          {:id (str (random-uuid)) :type "snippet" :project-id scope
                           :content "sha" :tags [tags/carto-tag tags/perfile-hash-tag
                                                 (tags/file-path-tag (str (io/file root path)))
                                                 (tags/sha-tag "sha")]}))
                detect #(common/result-payload (handler/handle-carto-detect {:detector detector :scope scope}))]
            (index! "lib/a.clj")
            (reset! delay-read? true)
            (let [pending (binding [sut/*wait-ms* 0] (detect))]
              (is (true? (:partial pending)))
              (is (nil? (:coverage pending)))
              (is (str/includes? (:warning pending) "could not be verified")))
            (deliver allow-reads true)
            (let [cached (detect)]
              (is (= "hit" (get-in cached [:cache :source])))
              (is (= 1 @runs))
              (is (= [] (:results cached)))
              (is (true? (:partial cached)))
              (is (= {:indexed 1 :expected 2 :ratio 0.5} (:coverage cached)))
              (is (str/includes? (:warning cached) (str "carto auto scope=" scope))))
            (index! "lib/b.cljc")
            (let [repaired (detect)]
              (is (false? (:partial repaired)))
              (is (= {:indexed 2 :expected 2 :ratio 1.0} (:coverage repaired)))
              (is (not (contains? repaired :warning)))))))
      (finally
        (deliver allow-reads true)
        (detectors/unregister! detector)
        (doseq [file (reverse (file-seq root))]
          (io/delete-file file true))))))

(deftest failed-measurement-caches-the-reason
  (let [root (.getCanonicalFile (.toFile (Files/createTempDirectory "carto-coverage-failure" (make-array FileAttribute 0))))
        scope (.getPath root)
        manifest (io/file root "deps.edn")
        source (io/file root "src" "a.clj")
        detector :coverage-test-failed
        detect #(common/result-payload (handler/handle-carto-detect {:detector detector :scope scope}))]
    (try
      (io/make-parents source)
      (spit source "(ns a)")
      (spit manifest "{:paths true}")
      (detectors/register! detector {:run-fn (constantly [])})
      (ports/with-ports {:memory/store (constantly (stub/create-store))}
        (binding [sut/*wait-ms* 15000]
          (let [failed (detect)]
            (is (true? (:partial failed)))
            (is (nil? (:coverage failed)))
            (is (re-find #"deps\.edn.*:paths" (or (:warning failed) "")))
            (spit manifest "{:paths [\"src\"]}")
            (let [cached (detect)]
              (is (true? (:partial cached)))
              (is (nil? (:coverage cached)))
              (is (= (:warning failed) (:warning cached)))))))
      (finally
        (detectors/unregister! detector)
        (doseq [file (reverse (file-seq root))]
          (io/delete-file file true))))))
