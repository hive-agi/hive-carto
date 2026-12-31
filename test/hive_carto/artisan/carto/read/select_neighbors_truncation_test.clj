;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.artisan.carto.read.select-neighbors-truncation-test
  "Locks the CARTO-PERF-TRUNCATION fix: select-neighbors must surface a
   :carto/dropped count when per-item projection drops neighbors, so a
   truncated caller/callee list is never silently read as complete."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.string :as str]
            [hive-carto.artisan.carto.read.edge-helpers :as edges]))

(defn- edge [from]
  {:kg-edge/from from :kg-edge/relation :depends-on :kg-edge/confidence 0.9})

(def ^:private opts-base
  {:relation :depends-on :neighbor-key :kg-edge/from :id-set #{}})

(defn- run [edges* row-fn]
  (edges/select-neighbors edges* (assoc opts-base :edge->row-fn row-fn)))

(deftest no-drops-no-truncation-meta
  (testing "every neighbor projects -> plain vector, no truncation metadata"
    (let [rows (run (map edge ["a" "b" "c"])
                    (fn [nid conf] {:qn nid :id nid :confidence conf}))]
      (is (= 3 (count rows)))
      (is (nil? (edges/truncation-info rows)))
      (is (nil? (:carto/dropped (meta rows)))))))

(deftest dropped-neighbors-surface-truncation
  (testing "a projection that returns nil (timeout/error) is dropped AND counted"
    (let [rows (run (map edge ["a" "drop1" "b" "drop2"])
                    (fn [nid conf]
                      (when-not (str/starts-with? nid "drop")
                        {:qn nid :id nid :confidence conf})))]
      (is (= 2 (count rows)) "only the surviving rows are returned")
      (is (= {:carto/dropped 2 :carto/total 4} (meta rows)))
      (is (= {:truncated true :dropped 2 :total 4 :authoritative false}
             (edges/truncation-info rows))))))

(deftest empty-edges-empty-result
  (is (= [] (run [] (fn [_ _] {}))))
  (is (nil? (edges/truncation-info []))))
